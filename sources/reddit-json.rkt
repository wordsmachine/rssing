#lang racket

(require srfi/26)  ; cut macro
(require srfi/19)  ; seconds->date
(require racket/list)

(require "../article.rkt")
(require "../feed.rkt")
(require "../utils/dates.rkt")
(require "../utils/http.rkt")
(require "../utils/json.rkt")
(require "../utils/threading.rkt")

(provide reddit-json-feed)

; The host of the redlib instance to use in generated feeds
; redlib.arm32.ax will redirect to whatever instance I currently prefer
(define redlib-host (make-parameter "redlib.arm32.ax"))
; Rewrite reddit.com URLs in generated content to point at the redlib instance
(define (rewrite-urls url-string)
  (string-replace url-string "www.reddit.com" (redlib-host) #:all? #t))

; Reddit OAuth (Redlib-style). The primary client is Reddit's public Android
; app client id; if that is rejected we fall back to the generic web-auth
; client, mirroring Redlib.
(define oauth-android-basic-auth "Basic b2hYcG9xclpZdWIxa2c6")
(define oauth-android-auth-url "https://www.reddit.com/auth/v2/oauth/access-token/loid")
(define oauth-android-body "{\"scopes\":[\"*\",\"email\",\"pii\"]}")
(define oauth-android-user-agents
  '("Reddit/Version 2024.37.0/Build 1888053/Android 14"
    "Reddit/Version 2025.01.0/Build 2182648/Android 14"
    "Reddit/Version 2025.06.0/Build 2493653/Android 15"))
(define oauth-webauth-basic-auth "Basic M1hmQkpXbGlIdnFBQ25YcmZJWWxMdzo=")
(define oauth-webauth-auth-url "https://www.reddit.com/api/v1/access_token")
(define oauth-webauth-user-agent
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:134.0) Gecko/20100101 Firefox/134.0")
(define oauth-data-host "oauth.reddit.com")

; A random UUID v4 string, for client-vendor-id / X-Reddit-Device-Id.
(define (make-uuid)
  (define (hex-char) (string (string-ref "0123456789abcdef" (random 16))))
  (define (hex-run n) (string-join (map (λ (_) (hex-char)) (range n)) ""))
  (string-join (list (hex-run 8)
                     (hex-run 4)
                     (string-append "4" (hex-run 3))
                     (string-append (string (string-ref "89ab" (random 4))) (hex-run 3))
                     (hex-run 12))
               "-"))

; A random 20-character alphanumeric device id.
(define (make-device-id)
  (define alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
  (string-join (map (λ (_) (string (string-ref alphabet (random (string-length alphabet)))))
                    (range 20))
              ""))

; One OAuth login attempt with a single client.
; Returns a login thunk on success, else #f.
(define (oauth-login-attempt label post-url post-headers body user-agent)
  (define-values (status-code response-headers body-bytes)
    (http-request-once post-url #:method 'post #:headers post-headers #:data body))
  (unless (and (number? status-code) (= status-code 200))
    (displayln (format "oauth login attempt [~a]: status ~a body ~a"
                       label status-code
                       (bytes->string/latin-1 body-bytes))))
  (if (and (number? status-code) (= status-code 200))
      (let* ([jsexpr (read-json (open-input-bytes body-bytes))]
             [access-token (hash-ref jsexpr 'access_token)])
        (if (string? access-token)
            (let ([loid (header-value response-headers "x-reddit-loid")]
                  [session (header-value response-headers "x-reddit-session")])
              (lambda (path)
                (http-request (string-append "https://" oauth-data-host path)
                              #:headers (list (string-append "Authorization: Bearer " access-token)
                                              (string-append "x-reddit-loid: " loid)
                                              (string-append "x-reddit-session: " session)
                                              "Accept: */*"
                                              (string-append "User-Agent: " user-agent)))))
            #f))
      #f))

; Authenticate against Reddit's OAuth endpoint, trying the Android-app client
; first and falling back to the generic web-auth client.
; Returns a procedure that, given a path such as
;   "/user/97cweb/submitted.json?sort=new&limit=25",
; performs an authorized GET against oauth.reddit.com and returns
; (values status-code headers body-bytes).
(define (reddit-oauth-login)
  (define (android-login)
    (define user-agent (list-ref oauth-android-user-agents (random (length oauth-android-user-agents))))
    (define vendor-id (make-uuid))
    (oauth-login-attempt "android" oauth-android-auth-url
                         (list (string-append "Authorization: " oauth-android-basic-auth)
                               "Accept: */*"
                               (string-append "User-Agent: " user-agent)
                               "x-reddit-retry: algo=no-retries"
                               "x-reddit-compression: 1"
                               "x-reddit-qos: 1.000"
                               "x-reddit-media-codecs: available-codecs=video/avc, video/hevc, video/x-vnd.on2.vp9"
                               "Content-Type: application/json; charset=UTF-8"
                               (string-append "client-vendor-id: " vendor-id)
                               (string-append "X-Reddit-Device-Id: " vendor-id))
                         oauth-android-body
                         user-agent))
  (define (webauth-login)
    (define device-id (make-device-id))
    (oauth-login-attempt "webauth" oauth-webauth-auth-url
                         (list (string-append "Authorization: " oauth-webauth-basic-auth)
                               "Accept: */*"
                               "Accept-Language: en-US,en;q=0.5"
                               (string-append "User-Agent: " oauth-webauth-user-agent)
                               "Content-Type: application/x-www-form-urlencoded"
                               "Sec-GPC: 1")
                         (string-append "grant_type=https%3A%2F%2Foauth.reddit.com%2Fgrants%2Finstalled_client&device_id=" device-id)
                         oauth-webauth-user-agent))
  (define (try-login thunk label)
    (with-handlers ([exn:fail? (λ (e)
                                 (displayln (format "oauth login [~a] raised: ~a" label (exn-message e)))
                                 #f)])
      (define result (thunk))
      (when result
        (displayln (format "oauth login [~a] succeeded" label)))
      result))
  (define login
    (or (try-login android-login "android")
        (try-login webauth-login "webauth")))
  (unless login
    (raise (exn:fail
            "could not obtain a Reddit OAuth access token"
            (current-continuation-marks))))
  login)

; Fetch one page of a user's newest submissions.
; Returns a pair (cons article-list next-page-cursor).
; If subreddit is not 'any, only posts in that subreddit are included.
(define (reddit-json-user-submissions login username
                                      #:after     [after     #f]
                                      #:limit     [limit     10]
                                      #:subreddit [subreddit 'any])
  (define query
    (string-append "/user/" username "/submitted.json?sort=new&limit=" (~a limit)
                  (if after (string-append "&after=" after) "")))
  (define-values (status-code headers body-bytes) (login query))
  (ensure-success-status-code status-code)
  (define jsexpr (read-json (open-input-bytes body-bytes)))
  (define data (hash-ref jsexpr 'data))
  (define after-cursor (let ([a (hash-ref data 'after)]) (if (string? a) a #f)))
  ; Reddit names the creation timestamp "created_utc" (a float); fall back to
  ; "created" for compatibility.
  (define (created-ts child-data)
    (let ([cu (hash-ref child-data 'created_utc #f)])
      (if (number? cu) cu (hash-ref child-data 'created #f))))
  (define (in-subreddit? child-data)
    (or (eqv? subreddit 'any)
        (string-ci=? (hash-ref child-data 'subreddit) subreddit)))
  (define articles
    (map (λ (child)
           (define child-data (hash-ref child 'data))
           (article/kw
             #:id (format "tag:rssing.arm32.ax,2025-03-02:reddit/~a" (hash-ref child-data 'name))
             #:title (hash-ref child-data 'title)
             #:url (rewrite-urls (hash-ref child-data 'url))
             #:content (if (string? (hash-ref child-data 'selftext_html))
                            (cons 'html (rewrite-urls (hash-ref child-data 'selftext_html)))
                            (cons 'text (if (string? (hash-ref child-data 'selftext))
                                              (hash-ref child-data 'selftext) "")))
             #:date-updated (if (number? (hash-ref child-data 'edited))
                                 (seconds->date (hash-ref child-data 'edited) #f)
                                 (seconds->date (created-ts child-data) #f))
             #:date-published (seconds->date (created-ts child-data) #f)
             #:extra-metadata `((author
                                 (name ,(format "/u/~a" (hash-ref child-data 'author)))
                                 (uri ,(format "https://~a/user/~a" (redlib-host) (hash-ref child-data 'author)))))))
         (filter (λ (child) (in-subreddit? (hash-ref child 'data)))
                 (hash-ref data 'children))))
  (cons articles after-cursor))

; Fetch a user's newest submissions across up to max-pages pages.
(define (reddit-json-user-submissions* login username
                                       #:subreddit  [subreddit  'any]
                                       #:max-pages  [max-pages  3]
                                       #:page-limit [page-limit 25])
  (let loop ([after #f] [pages-left max-pages])
    (let ([result (reddit-json-user-submissions login username
                                                #:after after
                                                #:limit page-limit
                                                #:subreddit subreddit)])
      (let* ([articles   (car result)]
             [next-after (cdr result)])
        (if (and next-after (> pages-left 1))
            (append articles (loop next-after (- pages-left 1)))
            articles)))))

(define (reddit-json-feed #:slug slug #:title title #:username username
                          #:subreddit [subreddit 'any])
  (feed/kw #:filename (format "~a.atom" slug)
           #:id       (format "tag:rssing.arm32.ax,2025-02-24:feed/~a" slug)
           #:title    title
           #:articles (λ ()
                        (let ([login (reddit-oauth-login)])
                          (filter (cut article-title-contains? <> title)
                                  (reddit-json-user-submissions* login username
                                                                #:subreddit subreddit))))))
