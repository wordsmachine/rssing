#lang racket
; HTTP request helper built on curl.
;
; Racket's own HTTP clients (net/http-client, net/url) transmit requests with
; LF-only line endings, which Reddit's WAF rejects with a 403 "network policy"
; block.  curl speaks the protocol correctly (CRLF line endings, TLS, HTTP/2)
; and honours HTTP(S)_PROXY, so this module shells out to curl for every
; request.
;
; The response body and headers are dumped to temporary files (curl -o / -D);
; the final status code is requested on stdout (-w '%{http_code}').

(require "./threading.rkt")

(provide http-request)
(provide http-request/retry)
(provide ensure-success-status-code)
(provide header-value)
(provide (struct-out exn:fail:network:http))

(require racket/system
         racket/file
         racket/list
         racket/port
         racket/string)

(struct exn:fail:network:http exn:fail:network (status-code reason-phrase)
  #:extra-constructor-name make-exn:fail:network:http
  #:transparent)

; Raise exn:fail:network:http unless status-code is a 2xx code.
(define (ensure-success-status-code status-code)
  (when (or (not (number? status-code))
            (< status-code 200)
            (> status-code 299))
    (raise (make-exn:fail:network:http
            (format "HTTP status code does not indicate success: ~a" status-code)
            (current-continuation-marks)
            (if (number? status-code) status-code 0)
            ""))))

; Look up a response header value by case-insensitive name. `headers` is a list
; of "Name: value" lines (status lines and blank lines have been dropped).
; Returns #f if the header is not present.
(define (header-value headers header-name)
  (define prefix (string-append header-name ":"))
  (define n (string-length prefix))
  (define line
    (findf (λ (l) (and (>= (string-length l) n)
                        (string-ci=? (substring l 0 n) prefix)))
           headers))
  (and line (string-trim (substring line n))))

; True when `line` looks like an HTTP header line "Name: value", as opposed to
; a status line ("HTTP/...") or a blank line.
(define (header-line? line)
  (and (not (string=? line ""))
       (regexp-match #rx"^[A-Za-z0-9-]+:" line)))

; Read the response header lines dumped by `curl -D`.
(define (read-response-header-lines path)
  (if (file-exists? path)
      (filter header-line?
              (string-split (call-with-input-file path #:mode 'text port->string) "\r\n"))
      '()))

; Racket's process* does not search PATH, so resolve curl to an absolute path.
(define (curl-executable)
  (or (find-executable-path "curl") "curl"))

; Run a single HTTP request by shelling out to curl. Returns
; (values status-code headers body-bytes), where headers is a list of
; "Name: value" lines.
(define (http-request url
                      #:method   [method   'get]
                      #:headers  [headers  '()]
                      #:data     [data     #f]
                      #:max-time [max-time 30])
  (define tmp-dir (make-temporary-directory))
  (define body-file    (build-path tmp-dir "body"))
  (define headers-file (build-path tmp-dir "headers"))
  (define data-file    (and data (build-path tmp-dir "data")))
  (define (cleanup)
    (when (directory-exists? tmp-dir)
      (delete-directory/files tmp-dir)))
  (with-handlers ([exn:fail? (λ (e) (cleanup) (raise e))])
    (when data
      (call-with-output-file data-file
        #:exists 'truncate/replace
        #:mode 'binary
        (λ (out) (write-bytes (if (bytes? data) data (string->bytes/utf-8 data)) out))))
    (define curl-args
      (~> (list (curl-executable)
                "-sS"
                "--max-time" (number->string max-time)
                "-D" (path->string headers-file)
                "-o" (path->string body-file)
                "-w" "%{http_code}"
                "-X" (string-upcase (symbol->string method)))
          (append (append-map (λ (h) (list "-H" h)) headers))
          (append (if data
                      (list "--data-binary" (string-append "@" (path->string data-file)))
                      '()))
          (append (list url))))
    (define out-buf (open-output-bytes))
    (define err-buf (open-output-bytes))
    (define results (apply process*/ports out-buf #f err-buf curl-args))
    (define control (list-ref results 4))
    (control 'wait)
    (define exit-code (control 'exit-code))
    (define out-bytes (get-output-bytes out-buf))
    (define err-bytes (get-output-bytes err-buf))
    (define body-bytes
      (if (file-exists? body-file)
          (call-with-input-file body-file #:mode 'binary port->bytes)
          (bytes)))
    (define header-lines (read-response-header-lines headers-file))
    (cleanup)
    (unless (and (integer? exit-code) (zero? exit-code))
      (raise (exn:fail
              (format "curl exited with status ~a while requesting ~a: ~a"
                      exit-code url (bytes->string/utf-8 err-bytes))
              (current-continuation-marks))))
    (define status-code
      (string->number (string-trim (bytes->string/utf-8 out-bytes))))
    (values status-code header-lines body-bytes)))

; Whether a request that returned this status code should be retried.
(define (retryable-status? status-code)
  (or (not (number? status-code))
      (< status-code 200)
      (>= status-code 500)
      (= status-code 429)
      (= status-code 403)))

; How long to sleep before the next retry, based on the rate-limit headers.
(define (retry-delay status-code headers)
  (define reset (string->number (or (header-value headers "x-ratelimit-reset") "")))
  (define after (string->number (or (header-value headers "retry-after") "")))
  (define minimum (if (= status-code 403) 10 5))
  (cond [reset (+ reset 1)]
        [after (+ after 1)]
        [else  minimum]))

; Retry wrapper around http-request. Retries on rate-limit (429), forbidden
; (403) and server-error (5xx) responses, sleeping based on the
; x-ratelimit-reset or Retry-After response header when present.
(define (http-request/retry url
                            #:method   [method   'get]
                            #:headers  [headers  '()]
                            #:data     [data     #f]
                            #:max-time [max-time 30]
                            #:max-retry-attempts [max-retry-attempts 3])
  (let retry ([attempts-left max-retry-attempts])
    (define-values (status-code response-headers body-bytes)
      (http-request url #:method method #:headers headers #:data data #:max-time max-time))
    (if (retryable-status? status-code)
        (if (zero? attempts-left)
            (raise (make-exn:fail:network:http
                    (format "HTTP status code does not indicate success: ~a (after ~a retries)"
                            status-code max-retry-attempts)
                    (current-continuation-marks)
                    (if (number? status-code) status-code 0)
                    ""))
            (let ([delay (retry-delay status-code response-headers)])
              (printf "HTTP ~a; retrying in ~a second(s) (~a attempt(s) left)~n"
                      status-code delay attempts-left)
              (sleep delay)
              (retry (- attempts-left 1))))
        (values status-code response-headers body-bytes))))

; vim: sw=2 ts=2 et
