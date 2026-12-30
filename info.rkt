#lang info
(define collection "portrait-source-check")
(define deps '("base"))
(define build-deps '("scribble-lib" "racket-doc" "rackunit-lib"))
(define scribblings '(("scribblings/portrait-source-check.scrbl" ())))
(define pkg-desc "Zero-dependency Racket library for inspecting binary portrait image headers and validating public visual-search source URLs.")
(define version "0.1.0")
(define pkg-authors '(facelookup))
(define license 'MIT)
