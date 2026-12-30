#lang racket/base

(require racket/contract
         racket/list
         racket/math
         racket/string
         net/url)

(provide
 (struct-out image-header)
 (struct-out normalized-url)
 (struct-out audited-match)
 (contract-out
  [inspect-image-header (-> bytes? image-header?)]
  [normalize-public-url (-> string? normalized-url?)]
  [classify-match (->* (real? (or/c #f string?))
                       (#:thumbnail-ok? boolean?
                        #:http-status (or/c #f exact-integer?))
                       audited-match?)]))

(struct image-header (format width height) #:transparent)
(struct normalized-url (url host) #:transparent)
(struct audited-match (state similarity url host note) #:transparent)

(define tracking-params
  '("utm_source" "utm_medium" "utm_campaign" "utm_term" "utm_content"
    "fbclid" "gclid" "ref"))

(define (u16-be bs off)
  (bitwise-ior (arithmetic-shift (bytes-ref bs off) 8)
               (bytes-ref bs (+ off 1))))

(define (u16-le bs off)
  (bitwise-ior (bytes-ref bs off)
               (arithmetic-shift (bytes-ref bs (+ off 1)) 8)))

(define (u32-be bs off)
  (bitwise-ior (arithmetic-shift (bytes-ref bs off) 24)
               (arithmetic-shift (bytes-ref bs (+ off 1)) 16)
               (arithmetic-shift (bytes-ref bs (+ off 2)) 8)
               (bytes-ref bs (+ off 3))))

(define (u32-le bs off)
  (bitwise-ior (bytes-ref bs off)
               (arithmetic-shift (bytes-ref bs (+ off 1)) 8)
               (arithmetic-shift (bytes-ref bs (+ off 2)) 16)
               (arithmetic-shift (bytes-ref bs (+ off 3)) 24)))

(define (inspect-image-header bs)
  (define n (bytes-length bs))
  (when (= n 0)
    (error 'inspect-image-header "image byte buffer is empty"))
  (cond
    ;; PNG
    [(and (>= n 8) (bytes=? (subbytes bs 0 8) #"\211PNG\r\n\32\n"))
     (when (or (< n 24) (not (bytes=? (subbytes bs 12 16) #"IHDR")))
       (error 'inspect-image-header "truncated PNG header"))
     (define w (u32-be bs 16))
     (define h (u32-be bs 20))
     (when (or (<= w 0) (<= h 0))
       (error 'inspect-image-header "PNG dimensions must be positive"))
     (image-header 'png w h)]

    ;; GIF
    [(and (>= n 6)
          (or (bytes=? (subbytes bs 0 6) #"GIF87a")
              (bytes=? (subbytes bs 0 6) #"GIF89a")))
     (when (< n 10)
       (error 'inspect-image-header "truncated GIF header"))
     (define w (u16-le bs 6))
     (define h (u16-le bs 8))
     (when (or (<= w 0) (<= h 0))
       (error 'inspect-image-header "GIF dimensions must be positive"))
     (image-header 'gif w h)]

    ;; WebP
    [(and (>= n 4) (bytes=? (subbytes bs 0 4) #"RIFF"))
     (when (or (< n 16) (not (bytes=? (subbytes bs 8 12) #"WEBP")))
       (error 'inspect-image-header "truncated WebP header"))
     (define chunk (subbytes bs 12 16))
     (cond
       [(bytes=? chunk #"VP8X")
        (when (< n 30) (error 'inspect-image-header "truncated WebP VP8X header"))
        (define w (+ 1 (bitwise-ior (bytes-ref bs 24)
                                    (arithmetic-shift (bytes-ref bs 25) 8)
                                    (arithmetic-shift (bytes-ref bs 26) 16))))
        (define h (+ 1 (bitwise-ior (bytes-ref bs 27)
                                    (arithmetic-shift (bytes-ref bs 28) 8)
                                    (arithmetic-shift (bytes-ref bs 29) 16))))
        (image-header 'webp w h)]
       [(bytes=? chunk #"VP8 ")
        (when (or (< n 30)
                  (not (= (bytes-ref bs 23) #x9d))
                  (not (= (bytes-ref bs 24) #x01))
                  (not (= (bytes-ref bs 25) #x2a)))
          (error 'inspect-image-header "truncated WebP VP8 header"))
        (define w (bitwise-and (u16-le bs 26) #x3fff))
        (define h (bitwise-and (u16-le bs 28) #x3fff))
        (when (or (<= w 0) (<= h 0))
          (error 'inspect-image-header "WebP VP8 dimensions must be positive"))
        (image-header 'webp w h)]
       [(bytes=? chunk #"VP8L")
        (when (or (< n 25) (not (= (bytes-ref bs 20) #x2f)))
          (error 'inspect-image-header "truncated WebP VP8L header"))
        (define bits (u32-le bs 21))
        (image-header 'webp
                      (+ 1 (bitwise-and bits #x3fff))
                      (+ 1 (bitwise-and (arithmetic-shift bits -14) #x3fff)))]
       [else (error 'inspect-image-header "unsupported WebP chunk")])]

    ;; JPEG
    [(and (>= n 2) (= (bytes-ref bs 0) #xff) (= (bytes-ref bs 1) #xd8))
     (let loop ([i 2])
       (when (>= (+ i 1) n)
         (error 'inspect-image-header "truncated JPEG header without SOF marker"))
       (unless (= (bytes-ref bs i) #xff)
         (error 'inspect-image-header "corrupt JPEG marker stream"))
       (define j
         (let skip ([k i])
           (if (and (< k n) (= (bytes-ref bs k) #xff)) (skip (+ k 1)) k)))
       (when (>= j n)
         (error 'inspect-image-header "truncated JPEG header without SOF marker"))
       (define marker (bytes-ref bs j))
       (define pos (+ j 1))
       (cond
         [(or (= marker #xd9) (= marker #xda))
          (error 'inspect-image-header "truncated JPEG header without SOF marker")]
         [(or (<= #xd0 marker #xd8) (= marker #x01))
          (loop pos)]
         [else
          (when (> (+ pos 2) n)
            (error 'inspect-image-header "truncated JPEG segment"))
          (define seg-len (u16-be bs pos))
          (when (or (< seg-len 2) (> (+ pos seg-len) n))
            (error 'inspect-image-header "truncated JPEG segment length"))
          (if (member marker '(#xc0 #xc1 #xc2 #xc3 #xc5 #xc6 #xc7 #xc9 #xca #xcb #xcd #xce #xcf))
              (let ()
                (when (< seg-len 7)
                  (error 'inspect-image-header "truncated JPEG SOF segment"))
                (define h (u16-be bs (+ pos 3)))
                (define w (u16-be bs (+ pos 5)))
                (when (or (<= w 0) (<= h 0))
                  (error 'inspect-image-header "JPEG dimensions must be positive"))
                (image-header 'jpeg w h))
              (loop (+ pos seg-len)))]))]

    [else
     (error 'inspect-image-header "unsupported or unrecognized image signature")]))

(define (private-or-local-host? host)
  (define h (string-trim (string-downcase host) "." #:left? #f #:right? #t))
  (or (string=? h "")
      (string=? h "localhost")
      (string-suffix? h ".local")
      (string-prefix? h "127.")
      (string-prefix? h "10.")
      (string-prefix? h "192.168.")
      (string-prefix? h "169.254.")
      (string-prefix? h "0.")
      (string=? h "::1")
      (string-prefix? h "[")
      (not (string-contains? h "."))
      (let ([m (regexp-match #px"^172\\.(\\d+)\\.\\d+\\.\\d+$" h)])
        (and m
             (let ([second (string->number (cadr m))])
               (and second (<= 16 second 31)))))))

(define (normalize-public-url raw-url)
  (define trimmed (string-trim raw-url))
  (when (string=? trimmed "")
    (error 'normalize-public-url "URL must not be empty"))
  (define u
    (with-handlers ([exn:fail? (lambda (_) (error 'normalize-public-url "invalid URL syntax"))])
      (string->url trimmed)))
  (define scheme (and (url-scheme u) (string-downcase (url-scheme u))))
  (unless (or (equal? scheme "http") (equal? scheme "https"))
    (error 'normalize-public-url "only http and https URLs are supported"))
  (define host (and (url-host u) (string-downcase (url-host u))))
  (when (or (not host) (string=? host "") (url-user u))
    (error 'normalize-public-url "URL must include a clean public host"))
  (when (private-or-local-host? host)
    (error 'normalize-public-url "private or local hosts are not public web sources"))
  (define port (url-port u))
  (define keep-port
    (and port
         (not (or (and (equal? scheme "http") (= port 80))
                  (and (equal? scheme "https") (= port 443))))))
  (define kept-query
    (filter (lambda (kv)
              (define k (string-downcase (symbol->string (car kv))))
              (not (member k tracking-params)))
            (url-query u)))
  (define clean-path (if (null? (url-path u)) (list (path/param "" '())) (url-path u)))
  (define clean-u
    (struct-copy url u
                 [scheme scheme]
                 [user #f]
                 [host host]
                 [port (if keep-port port #f)]
                 [path-absolute? #t]
                 [path clean-path]
                 [query kept-query]
                 [fragment #f]))
  (normalized-url (url->string clean-u) host))

(define (classify-match similarity source-url
                        #:thumbnail-ok? [thumbnail-ok? #t]
                        #:http-status [http-status #f])
  (when (or (nan? similarity) (infinite? similarity) (< similarity 0.0) (> similarity 1.0))
    (error 'classify-match "similarity must be finite and between 0.0 and 1.0"))
  (when (and http-status (or (< http-status 100) (> http-status 599)))
    (error 'classify-match "http-status must be between 100 and 599"))
  (define trimmed (if source-url (string-trim source-url) ""))
  (cond
    [(string=? trimmed "")
     (if thumbnail-ok?
         (audited-match 'thumbnail-only similarity #f #f
                        "no source URL available; thumbnail alone does not verify page context")
         (audited-match 'unreachable similarity #f #f
                        "neither thumbnail nor source URL is available"))]
    [else
     (define norm (normalize-public-url trimmed))
     (cond
       [(and http-status (>= http-status 400))
        (audited-match 'unreachable similarity (normalized-url-url norm) (normalized-url-host norm)
                       (format "source URL returned HTTP ~a" http-status))]
       [thumbnail-ok?
        (audited-match 'verifiable similarity (normalized-url-url norm) (normalized-url-host norm)
                       "public source URL available for manual context inspection")]
       [else
        (audited-match 'source-only similarity (normalized-url-url norm) (normalized-url-host norm)
                       "thumbnail unavailable; inspect public source URL directly")])]))

(module+ test
  (require rackunit)

  ;; Valid PNG 512x256
  (define png-bytes
    (bytes #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a
           0 0 0 13 73 72 68 82
           0 0 2 0 0 0 1 0))
  (check-equal? (inspect-image-header png-bytes) (image-header 'png 512 256))

  ;; Valid GIF 320x240
  (define gif-bytes (bytes 71 73 70 56 57 97 #x40 #x01 #xf0 #x00))
  (check-equal? (inspect-image-header gif-bytes) (image-header 'gif 320 240))

  ;; URL normalization & rejection
  (check-equal?
   (normalize-public-url "https://EXAMPLE.org:443/p/1?utm_source=demo&id=7#frag")
   (normalized-url "https://example.org/p/1?id=7" "example.org"))
  (check-exn exn:fail? (lambda () (normalize-public-url "javascript:alert(1)")))
  (check-exn exn:fail? (lambda () (normalize-public-url "http://127.0.0.1/admin")))
  (check-exn exn:fail? (lambda () (inspect-image-header #"")))

  ;; Match classification
  (check-equal? (audited-match-state (classify-match 0.91 "https://example.org/a?ref=x" #:http-status 200))
                'verifiable)
  (check-equal? (audited-match-state (classify-match 0.74 #f #:thumbnail-ok? #t))
                'thumbnail-only)
  (check-equal? (audited-match-state (classify-match 0.62 "https://example.org/gone" #:http-status 404))
                'unreachable))
