#lang racket/base

(require file/gzip
         json
         net/cookies
         (only-in net/http-client http-conn-open!)
         net/http-easy
         net/http-easy/middleware
         net/url
         racket/class
         racket/match
         racket/port
         racket/system
         rackunit
         version/utils
         web-server/dispatch
         (only-in web-server/http
                  binding-id
                  binding:form-value
                  binding:file-filename
                  binding:file-content
                  bindings-assq
                  bindings-assq-all
                  header
                  header-value
                  headers-assq*
                  make-header
                  permanently
                  redirect-to
                  request-bindings/raw
                  request-headers/raw
                  request-post-data/raw
                  request-uri
                  response/empty
                  response/jsexpr
                  response/output
                  see-other
                  temporarily/same-method)
         "private/common.rkt")

(provide
 http-easy-tests)

(define (echo-uri req)
  (response/output
   (lambda (out)
     (display (url->string (request-uri req)) out))))

(define http-easy-tests
  (test-suite
   "http-easy"

   (test-suite
    "requesters"

    (test-case "can make plain requests"
      (call-with-web-server
       (lambda (_req)
         (response/output
          (lambda (out)
            (display "hello" out))))
       (lambda (addr)
         (check-equal? (response-body (get addr)) #"hello"))))

    (test-case "can make requests with query params"
      (call-with-web-server
       (lambda (req)
         (response/output
          (lambda (out)
            (write (for/list ([bind (request-bindings/raw req)])
                     (cons (bytes->string/utf-8 (binding-id bind))
                           (bytes->string/utf-8 (binding:form-value bind))))
                   out))))
       (lambda (addr)
         (check-equal?
          (read-response
           (get addr
                #:stream? #t
                #:params '((a . "1")
                           (a . "2")
                           (b . "3"))))
          '(("a" . "1")
            ("a" . "2")
            ("b" . "3")))

         (check-equal?
          (read-response
           (get (string->url (format "~a?a=0" addr))
                #:stream? #t
                #:params '((a . "1")
                           (a . "2")
                           (b . "3"))))
          '(("a" . "0")
            ("a" . "1")
            ("a" . "2")
            ("b" . "3"))))))

    (test-case "#:close? sends 'Connection: close' header"
      (call-with-web-server
       (lambda (req)
         (response/output
          (lambda (out)
            (write (header-value (headers-assq* #"connection" (request-headers/raw req))) out))))
       (lambda (addr)
         (check-equal?
          (read
           (open-input-bytes
            (response-body
             (get addr #:close? #t))))
          #"close"))))

    (test-suite
     "bodies"

     (test-case "can send bodies"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (display (request-post-data/raw req) out))))
        (lambda (addr)
          (check-equal? (response-body (post addr #:data #"hello")) #"hello")
          (check-equal? (response-body (post addr #:data "hello")) #"hello")
          (check-equal? (response-body (post addr #:data (open-input-string "hello"))) #"hello")))))

    (test-suite
     "auth"

     (test-case "can authenticate requests"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (match (headers-assq* #"authorization" (request-headers/raw req))
               [(header #"authorization" #"Basic QWxhZGRpbjpPcGVuU2VzYW1l")
                (write 'ok out)]

               [_
                (write 'fail out)]))))
        (lambda (addr)
          (check-equal?
           (read-response
            (get addr #:stream? #t)) 'fail)
          (check-equal?
           (read-response
            (get addr
                 #:stream? #t
                 #:auth (basic-auth "Aladdin" "OpenSesame")))
           'ok)))))

    (test-suite
     "json"

     (test-case "can send form payloads"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (write (for/list ([bind (in-list (request-bindings/raw req))])
                      (cons (binding-id bind) (binding:form-value bind)))
                    out))))
        (lambda (addr)
          (check-equal?
           (read-response
            (post addr
                  #:stream? #t
                  #:form '((hello . "world"))))
           '((#"hello" . #"world"))))))

     (test-case "can send json payloads"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (write (bytes->jsexpr (request-post-data/raw req)) out))))
        (lambda (addr)
          (check-equal?
           (read-response
            (post addr
                  #:stream? #t
                  #:json (hasheq 'hello "world")))
           (hasheq 'hello "world"))))))

    (test-suite
     "redirects"

     (test-case "30[12] redirects"
       (define-values (dispatch _)
         (dispatch-rules
          [("")
           (lambda (_)
             (redirect-to "/a" permanently))]

          [("a")
           (lambda (_)
             (redirect-to "/b"))]

          [("b")
           (lambda (_)
             (response/output
              (lambda (out)
                (display "hello" out))))]))

       (call-with-web-server
        dispatch
        (lambda (addr)
          (test-case "can follow redirects"
            (check-equal? (response-body (get addr)) #"hello"))

          (test-case "redirects can be exhausted"
            (check-equal?
             (response-status-code (get addr #:max-redirects 1))
             302)))))

     (test-case "relative redirects"
       (define (dispatch req)
         (match (url-path (request-uri req))
           [(list _ ... (path/param "start" '())) ;; noqa
            (define dest (bindings-assq #"dest" (request-bindings/raw req)))
            (redirect-to (if dest (bytes->string/utf-8 (binding:form-value dest)) "get"))]
           [_ (echo-uri req)]))

       (call-with-web-server
        dispatch
        (lambda (addr)
          (define start
            (format "~a/a/start" addr))
          (check-exn
           #rx"unsupported scheme: ftp"
           (lambda ()
             (define dest (format "~a/get" (regexp-replace #rx"^https?" addr "ftp")))
             (get start #:params `((dest . ,dest)))))
          (check-equal? (response-body (get start)) #"/a/get")
          (check-equal? (response-body (get start #:params `((dest . "/get")))) #"/get")
          (check-equal? (response-body (get start #:params `((dest . "?dest=/bar")))) #"/bar")
          (check-equal? (response-body (get start #:params '((dest . "x/../get")))) #"/a/get")
          (check-equal? (response-body (get start #:params '((dest . "x/..;v/get")))) #"/a/x/..;v/get")
          (check-equal? (response-body (get start #:params '((dest . ".")))) #"/a/")
          (check-equal? (response-body (get start #:params '((dest . "x/..")))) #"/a/")
          (check-equal? (response-body (get start #:params '((dest . "/a/b/..")))) #"/a/")
          (check-equal? (response-body (get start #:params '((dest . "/..")))) #"/")
          (check-equal? (response-body (get (format "~a/a/b/../start" addr) #:params '((dest . "../get")))) #"/get")
          (define absolute-dest (format "~a/x/../get" addr))
          (define scheme-relative-dest (regexp-replace #rx"^http:" absolute-dest ""))
          (check-equal? (response-body (get start #:params `((dest . ,absolute-dest)))) #"/get")
          (check-equal? (response-body (get start #:params `((dest . ,scheme-relative-dest)))) #"/get")
          (check-equal? (response-body (get (format "~a/a%252Fb/start" addr))) #"/a%252Fb/get"))))

     (test-case "fragment-only redirects preserve the request query"
       (for ([example (in-list '((""     "1"   #"/?x=1")
                                 ("#bob" "1"   #"/?x=1")
                                 ("#bob" "a+b" #"/?x=a%2Bb")))])
         (match-define (list location value expected) example)
         (define first-request? #t)
         (call-with-web-server
          (lambda (req)
            (cond
              [first-request?
               ;; XXX: redirect-to doesn't allow empty strings
               (set! first-request? #f)
               (response/output
                #:code 302
                #:message #"Temporary Redirect"
                #:headers (list (make-header #"Location" (string->bytes/utf-8 location)))
                void)]
              [else
               (echo-uri req)]))
          (lambda (addr)
            (define resp (get (format "~a/" addr) #:params `((x . ,value))))
            (check-equal? (response-body resp) expected)))))

     (test-case "scheme-relative redirects inherit HTTPS"
       (call-with-web-server
        (lambda (req)
          (if (equal? (url->string (request-uri req)) "/start")
              (redirect-to "//other.example/get")
              (echo-uri req)))
        (lambda (addr)
          (define destinations null)
          (define proxy
            (make-proxy
             (lambda (_) #t)
             (lambda (conn u _ssl)
               (set! destinations (cons (url->string u) destinations))
               (http-conn-open! conn "127.0.0.1" #:port (url-port (string->url addr))))))
          (parameterize ([current-session (make-session #:proxies (list proxy))])
            (check-equal? (response-body (get "https://example.org/start")) #"/get")
            (check-equal? (car destinations) "https://other.example/get")))))

     ;; xref: https://github.com/racket/racket/commit/4598ec50a5ba6c7e8d2142c242049edfbfa53f1e
     (when (version<=? "8.17" (version))
       (test-case "303 redirects change POST to GET and drop the payload and its headers"
         (define-values (dispatch _)
           (dispatch-rules
            [("")
             #:method "post"
             (lambda (_)
               (redirect-to "/a" see-other))]

            [("a")
             #:method "get"
             (lambda (req)
               (define headers (request-headers/raw req))
               (response/output
                (lambda (out)
                  (write (list (request-post-data/raw req)
                               (for/list ([name (in-list '(#"content-length" #"content-type"))]
                                          #:when (headers-assq* name headers))
                                 name))
                         out))))]))

         (call-with-web-server
          dispatch
          (lambda (addr)
            (check-equal? (read-response (post addr #:stream? #t #:json (hasheq 'x 1))) '(#f ()))))))

     (test-case "30[78] redirects preserve the request method"
       (define-values (dispatch _)
         (dispatch-rules
          [("307")
           #:method "post"
           (lambda (_)
             (redirect-to "/a" temporarily/same-method))]

          [("308")
           #:method "delete"
           (lambda (_)
             (response/output
              #:code 308
              #:headers (list (make-header #"Location" #"/b"))
              void))]

          [("a")
           #:method "post"
           (lambda (_)
             (response/output
              (lambda (out)
                (display "hello" out))))]

          [("b")
           #:method "delete"
           (lambda (_)
             (response/output
              (lambda (out)
                (display "goodbye" out))))]))

       (call-with-web-server
        dispatch
        (lambda (addr)
          (check-equal? (response-body (post (format "~a/307" addr))) #"hello")
          (check-equal? (response-body (delete (format "~a/308" addr))) #"goodbye"))))

     (test-case "307 redirects replay a port from its initial position or raise an error"
       (define bodies null)
       (call-with-web-server
        (lambda (req)
          (set! bodies (cons (request-post-data/raw req) bodies))
          (if (equal? (url->string (request-uri req)) "/start")
              (redirect-to "/end" temporarily/same-method)
              (response/empty)))
        (lambda (addr)
          (define start (format "~a/start" addr))
          (define body (open-input-bytes #"prefix-body"))
          (file-position body 7)
          (check-equal? (response-status-code (post start #:data body)) 204)
          (check-equal? bodies '(#"body" #"body"))
          (set! bodies null)
          (define-values (in out)
            (make-pipe))
          (write-bytes #"stream" out)
          (close-output-port out)
          (check-exn
           #rx"cannot rewind data"
           (lambda ()
             (post start #:data in)))
          (check-equal? bodies '(#"stream"))
          (close-input-port in))))

     (test-case "redirects to the explicit default HTTPS port retain auth"
       (call-with-web-server
        (lambda (req)
          (if (equal? (url->string (request-uri req)) "/start")
              (redirect-to "https://example.org:443/end")
              (response/output
               (lambda (out)
                 (define auth (headers-assq* #"authorization" (request-headers/raw req)))
                 (write (and auth (header-value auth)) out)))))
        (lambda (addr)
          (define proxy
            (make-proxy
             (lambda (_) #t)
             (lambda (conn _u _ssl)
               (http-conn-open! conn "127.0.0.1" #:port (url-port (string->url addr))))))
          (parameterize ([current-session (make-session #:proxies (list proxy))])
            (check-equal?
             (read-response (get "https://example.org/start" #:stream? #t #:auth (bearer-auth "token")))
             #"Bearer token")))))

     (test-case "redirects to other origins discard auth"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (if (headers-assq* #"authorization" (request-headers/raw req))
                 (write 'fail out)
                 (write 'ok out)))))
        (lambda (addr-1)
          (define-values (dispatch _)
            (dispatch-rules
             [("")
              (lambda (_)
                (redirect-to "/a"))]

             [("a")
              (lambda (_)
                (redirect-to addr-1))]))

          (call-with-web-server
           (lambda (req)
             (match (headers-assq* #"authorization" (request-headers/raw req))
               [(header #"authorization" #"Basic QWxhZGRpbjpPcGVuU2VzYW1l")
                (dispatch req)]

               [_
                (response/output
                 (lambda (out)
                   (write 'fail/auth out)))]))
           (lambda (addr-2)
             (check-equal?
              (read-response
               (get addr-2
                    #:stream? #t
                    #:auth (basic-auth "Aladdin" "OpenSesame")))
              'ok)))))))

    (test-suite
     "cookies"

     (test-case "cookies are discarded by default"
       (call-with-web-server
        (lambda (req)
          (response/output
           #:headers (list (make-header #"set-cookie" (cookie->set-cookie-header
                                                       (make-cookie "a-cookie" "hello"))))
           (lambda (out)
             (write (headers-assq* #"cookie" (request-headers/raw req)) out))))
        (lambda (addr)
          (check-false (read-response (get addr #:stream? #t)))
          (check-false (read-response (get addr #:stream? #t))))))

     (test-case "cookie jars preserve cookies"
       (call-with-web-server
        (lambda (req)
          (response/output
           #:headers (list (make-header #"set-cookie" (cookie->set-cookie-header
                                                       (make-cookie "a-cookie" "hello"))))
           (lambda (out)
             (cond
               [(headers-assq* #"cookie" (request-headers/raw req))
                => (lambda (hdr)
                     (write (header-value hdr) out))]

               [else (write #f out)]))))
        (lambda (addr)
          (parameterize ([current-session (make-session #:cookie-jar (new list-cookie-jar%))])
            (check-false (read-response (get addr #:stream? #t)))
            (check-equal? (read-response (get addr #:stream? #t))
                          #"a-cookie=hello"))))))

    (test-suite
     "timeouts"

     (test-case "raises response timeouts when the remote end is too slow"
       (define counter 0)
       (call-with-web-server
        (lambda (_req)
          (sleep 3)
          (response/output
           (lambda (out)
             (define id counter)
             (set! counter (add1 counter))
             (fprintf out "hello (~a)" id))))
        (lambda (addr)
          (check-exn
           exn:fail:http-easy:timeout?
           (lambda ()
             (get addr #:timeouts (make-timeout-config #:request 1))))
          ;; Issue #21
          (check-equal?
           (response-body (get addr))
           #"hello (1)"))))

     (test-case "waits for the response when the timeouts are #f"
       (call-with-web-server
        (lambda (_req)
          (sync (system-idle-evt))
          (response/output
           (lambda (out)
             (write-string "hello" out))))
        (lambda (addr)
          (define timeouts
            (make-timeout-config
             #:lease #f
             #:connect #f
             #:request #f))
          (check-equal?
           (response-body (get addr #:timeouts timeouts))
           #"hello")))))

    (test-suite
     "multipart payloads"

     (test-case "uploads files"
       (call-with-web-server
        (lambda (req)
          (response/output
           (lambda (out)
             (write
              (for/list ([f (in-list (bindings-assq-all #"f" (request-bindings/raw req)))])
                (cons (binding:file-filename f)
                      (binding:file-content f)))
              out))))
        (lambda (addr)
          (parameterize ([current-session (make-session)])
            (check-equal?
             (read-response
              (post
               #:stream? #t
               #:data (multipart-payload
                       (field-part "a" (open-input-string "hello"))
                       (file-part "f" (open-input-string "{}") "a.json")
                       (file-part "f" (open-input-string "{}") "b.json"))
               addr))
             (list
              (cons #"a.json" #"{}")
              (cons #"b.json" #"{}"))))))))

    (test-suite
     "non-compliant servers"

     ;; xref: racket-http-easy#18
     (test-case "response without status reason"
       (call-with-tcp-server
        (lambda (_lines out)
          (fprintf out "HTTP/1.1 200\r\n")
          (fprintf out "Connection: close\r\n")
          (fprintf out "Content-Length: 5\r\n")
          (fprintf out "\r\n")
          (fprintf out "hello"))
        (lambda (port)
          (check-equal?
           (response-body
            (get (format "http://127.0.0.1:~a" port)))
           #"hello"))))

     ;; xref: https://chrt.fm/track/E341G/dts.podtrac.com/redirect.mp3/prfx.byspotify.com/e/rss.art19.com/episodes/f441d319-c90a-4632-bed5-5bd3e596018e.mp3?rss_browser=BAhJIg9Qb2RjYXRjaGVyBjoGRVQ%3D--8c940e38b58f38097352f6f4709902a1b7f12844
     (test-case "redirect to location with encoded + in path"
       (define fragment-sent? #f)
       (call-with-tcp-server
        (lambda (lines out)
          (match (car lines)
            ["GET / HTTP/1.1"
             (fprintf out "HTTP/1.1 302 Found\r\n")
             (fprintf out "Location: /a%2Bb.mp3\r\n")
             (fprintf out "\r\n")]
            ["GET /chain HTTP/1.1"
             (fprintf out "HTTP/1.1 302 Found\r\nLocation: /a%2Bb.mp3?q=a%2Bb\r\n\r\n")]
            ["GET /a%2Bb.mp3?q=a%2Bb HTTP/1.1"
             (cond
               [fragment-sent?
                (fprintf out "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")]
               [else
                (set! fragment-sent? #t)
                (fprintf out "HTTP/1.1 302 Found\r\nLocation: #bob\r\n\r\n")])]
            ["GET /a%2Bb.mp3 HTTP/1.1"
             (fprintf out "HTTP/1.1 200 OK\r\n")
             (fprintf out "Content-Length: 2\r\n")
             (fprintf out "\r\n")
             (fprintf out "ok")]
            [_
             (fprintf out "HTTP/1.1 400 Bad Request\r\n")
             (fprintf out "Content-Length: 3\r\n")
             (fprintf out "\r\n")
             (fprintf out "err")]))
        (lambda (port)
          (parameterize ([current-session (make-session)])
            (check-equal? (response-body (get (format "http://127.0.0.1:~a" port))) #"ok")
            (check-equal? (response-body (get (format "http://127.0.0.1:~a/chain" port))) #"ok")
            ;; https://github.com/Bogdanp/racket-http-easy/issues/25
            (check-equal? (response-body (get (string->url/literal (format "http://127.0.0.1:~a/a%2Bb.mp3" port)))) #"ok")))))

     (when (version<=? "8.17.0.6" (version))
       (test-case "response-close! on a server that won't respond in time"
         (define sema (make-semaphore))
         (call-with-tcp-server
          (lambda (_lines out)
            (fprintf out "HTTP/1.1 200 OK\r\n")
            (fprintf out "Content-Length: 1000\r\n")
            (fprintf out "\r\n")
            (flush-output out)
            (semaphore-wait sema))
          (lambda (port)
            (parameterize ([current-session (make-session)])
              (define resp (get #:stream? #t (format "http://127.0.0.1:~a" port)))
              (response-close! resp)
              (semaphore-post sema)
              (sync (system-idle-evt))
              (session-close! (current-session))))))

       (test-case "response-close! on a stalled gzip-encoded response"
         (define sema (make-semaphore))
         (define data
           (let ([out (open-output-bytes)])
             (gzip-through-ports (open-input-bytes (make-bytes 200000 65)) out #f 0)
             (get-output-bytes out)))
         (define partial-data
           (subbytes data 0 (quotient (bytes-length data) 2)))
         (call-with-tcp-server
          (lambda (_lines out)
            (fprintf out "HTTP/1.1 200 OK\r\n")
            (fprintf out "Transfer-Encoding: chunked\r\n")
            (fprintf out "Content-Encoding: gzip\r\n")
            (fprintf out "\r\n")
            (fprintf out "~x\r\n" (bytes-length partial-data))
            (write-bytes partial-data out)
            (fprintf out "\r\n")
            (flush-output out)
            (semaphore-wait sema))
          (lambda (port)
            (parameterize ([current-session (make-session)])
              (define resp (get #:stream? #t (format "http://127.0.0.1:~a" port)))
              (define close-thd
                (thread
                 (lambda ()
                   (response-close! resp))))
              (define closed?
                (and (sync/timeout 5 close-thd) #t))
              (semaphore-post sema)
              (sync (system-idle-evt))
              (session-close! (current-session))
              (check-true closed?)))))))

    (test-suite
     "custom port"

     ;; xref: racket-http-easy#26
     (test-case "can commit peeked progress"
       (call-with-web-server
        (lambda (_req)
          (response/output
           (lambda (out)
             (displayln "hello, world!" out))))
        (lambda (addr)
          (parameterize ([current-session (make-session)])
            (define r (get #:stream? #t addr))
            (define in (response-output r))
            (check-equal? (peek-bytes 5 0 in) #"hello")
            (check-true (port-commit-peeked 5 (port-progress-evt in) always-evt in))
            (check-equal? (read-bytes 8 in) #", world!")))))))

   (test-case "handles connect errors"
     (check-exn
      #rx"tcp-connect: host not found"
      (lambda ()
        (get "http://adomainthatdoesnotexist.com"))))

   ;; This is similar to a test I wrote for http-client in the
   ;; net-test pkg and depends on its rst-server.
   (when (memq (system-type 'os) '(unix macosx))
     (test-case "handles RST"
       (match-define (list stdout stdin _pid stderr _control)
         (parameterize ([subprocess-group-enabled #t])
           ;; The package server sets PLTSTDOUT to display GC logs, so
           ;; pass -W and -O here to ensure they're not displayed by
           ;; the subprocess.
           (process*
            (find-system-path 'exec-file)
            "-W" "error"
            "-O" "error"
            "-l" "tests/net/http-client/rst-server"
            "full")))
       (match (read-line stdout)
         [(regexp #rx"PORT: (.+)" (list _ (app string->number port)))
          (define stderr-thd (thread (lambda () (copy-port stderr (current-error-port)))))
          (define stdout-thd (thread (lambda () (copy-port stdout (current-output-port)))))
          (check-exn
           #rx"Connection reset by peer"
           (lambda ()
             (get (format "http://127.0.0.1:~a" port))))
          (kill-thread stderr-thd)
          (kill-thread stdout-thd)]
         [(? eof-object?)
          (define err
            (let ([out (open-output-string)])
              (copy-port stderr out)
              (get-output-string out)))
          ;; The server is not available on older versions of
          ;; Racket, so deal with that possibility.
          (unless (or (regexp-match? #rx"standard-module-name-resolver: collection not found" err)
                      (regexp-match? #rx"open-input-file: cannot open module file" err))
            (fail-check err))])
       (close-output-port stdin)
       (close-input-port stdout)
       (close-input-port stderr)))

   (test-suite
    "session"

    (test-suite
     "create"

     (test-case "cookie jar can be #f"
       (check-true (session? (make-session #:cookie-jar #f))))

     (test-case "cookie jar cannot be a symbol"
       (check-exn exn:fail:contract? (lambda () (make-session #:cookie-jar 'oops)))))

    (test-suite
     "breaks"

     (test-case "can break a request"
       (call-with-web-server
        (lambda (_req)
          (sleep 30)
          (response/output
           (lambda (out)
             (displayln "hello, world!" out))))
        (lambda (addr)
          (define thd
            (thread
             (lambda ()
               (with-handlers ([exn:break? void])
                 (get addr)))))
          (sync (system-idle-evt))
          (break-thread thd)
          (sync (system-idle-evt))
          (check-not-false (sync/timeout 0 thd)))))

     (test-case "breaking is safe"
       (define sema (make-semaphore))
       (for ([_ (in-range 10)])
         (call-with-web-server
          (lambda (_req)
            (response/output
             (lambda (out)
               (semaphore-wait sema)
               (displayln "hello, world!" out))))
          (lambda (addr)
            (parameterize ([current-session
                            (make-session
                             #:pool-config
                             (make-pool-config
                              #:max-size 1))])
              (define broken?-sema
                (make-semaphore))
              (define thd
                (thread
                 (lambda ()
                   (with-handlers ([exn:break? void])
                     (get addr))
                   (semaphore-post broken?-sema))))
              (sync (system-idle-evt))
              (break-thread thd)
              (semaphore-post sema)
              (semaphore-post sema)
              (semaphore-wait broken?-sema)
              (check-not-false (get addr))))))))

    (test-suite
     "close"

     (test-case "lease after close raises an error"
       (define s (make-session))
       (session-close! s)
       (check-exn
        #rx"http-easy: session closed"
        (lambda ()
          (session-request s "https://example.com")))))

    (let* ([timings (make-hash)]
           [timing-middleware
            (make-keyword-procedure
             (lambda (kws kw-args u k)
               (define-values (res cpu-time real-time gc-time)
                 (time-apply
                  (lambda ()
                    (keyword-apply k kws kw-args u null))
                  null))
               (hash-update!
                #;ht timings
                #;key u
                #;update-proc
                (lambda (timings)
                  (cons (list cpu-time real-time gc-time) timings))
                #;failure-result null)
               (car res)))]
           [token-box (box "token-1")]
           [oauth-middleware
            (make-keyword-procedure
             (lambda (kws kw-args u k)
               (match (keyword-apply k kws kw-args u null)
                 [(response #:status-code 401)
                  (set-box! token-box "token-2")
                  (keyword-apply k kws kw-args u null)]
                 [resp resp])))]
           [oauth-handler
            (lambda (req)
              (define heads
                (request-headers/raw req))
              (define token
                (let* ([v (headers-assq* #"authorization" heads)]
                       [v (header-value v)])
                  (bytes->string/utf-8 v #f 7)))
              (match token
                ["token-1"
                 (response/jsexpr
                  #:code 401
                  (hasheq 'error "token expired"))]
                ["token-2"
                 (response/jsexpr
                  (hasheq 'message "ok"))]
                ["token-3"
                 (response/jsexpr
                  #:code 401
                  (hasheq 'error "invalid token"))]))])
      (test-suite
       "middleware"

       (test-case "instrumentation"
         (call-with-web-server
          (lambda (_req)
            (response/empty))
          (lambda (addr)
            (parameterize ([current-session (make-session #:middleware timing-middleware)])
              (define res (get addr))
              (check-equal? (response-status-code res) 204)
              (check-not-false (hash-ref timings (string->url addr)))))))

       (test-case "oauth refresh"
         (call-with-web-server
          oauth-handler
          (lambda (addr)
            (set-box! token-box "token-1")
            (define (oauth url headers params)
              ((bearer-auth (unbox token-box)) url headers params))
            (parameterize ([current-session (make-session #:middleware oauth-middleware)])
              (check-equal? (response-status-code (get #:auth oauth addr)) 200)))))

       (test-case "composition"
         (call-with-web-server
          oauth-handler
          (lambda (addr)
            (set-box! token-box "token-1")
            (define (oauth url headers params)
              ((bearer-auth (unbox token-box)) url headers params))
            (define composed-middleware
              (compose-middleware oauth-middleware timing-middleware))
            (parameterize ([current-session (make-session #:middleware composed-middleware)])
              (check-equal? (response-status-code (get #:auth oauth addr)) 200)
              (check-= (length (hash-ref timings (string->url addr))) 2 0))))))))))

(module+ test
  (require rackunit/text-ui)
  (run-tests http-easy-tests))
