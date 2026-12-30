#lang scribble/manual

@(require (for-label racket/base
                     portrait-source-check))

@title{Portrait Source Check}
@author{Face Lookup Team}

@defmodule[portrait-source-check]

Zero-dependency Racket library for inspecting binary portrait image headers (PNG, JPEG, WebP, GIF) and auditing public visual-search destination URLs.

Maintained by the @hyperlink["https://facelookup.net/"]{Face Lookup} team to share lightweight, offline conventions for authorized portrait preflight checks and source-link auditing. All routines evaluate technical file headers and URL syntax locally; similarity scores never confirm identity on their own.

@section{Installation}

Install from the Racket package catalog:

@verbatim{raco pkg install portrait-source-check}

@section{Quick Start}

@codeblock{
#lang racket/base
(require portrait-source-check)

(define norm
  (normalize-public-url "https://EXAMPLE.org/p/1?utm_source=demo&id=7#top"))
(normalized-url-url norm)  ; => "https://example.org/p/1?id=7"
(normalized-url-host norm) ; => "example.org"

(classify-match 0.91 (normalized-url-url norm) #:http-status 200)
}

@section{API Reference}

@defstruct*[image-header ([format symbol?]
                          [width exact-positive-integer?]
                          [height exact-positive-integer?])]{
Represents the parsed image format (@racket['png], @racket['jpeg], @racket['webp], or @racket['gif]) and pixel dimensions.
}

@defstruct*[normalized-url ([url string?]
                            [host string?])]{
Represents a canonicalized public HTTP(S) URL with tracking parameters and fragments stripped, paired with its lowercase hostname.
}

@defstruct*[audited-match ([state symbol?]
                           [similarity real?]
                           [url (or/c #f string?)]
                           [host (or/c #f string?)]
                           [note string?])]{
Represents one classified visual-search result with @racket[state] in @racket['verifiable], @racket['source-only], @racket['thumbnail-only], or @racket['unreachable].
}

@defproc[(inspect-image-header [bs bytes?]) image-header?]{
Parses format and pixel dimensions from binary PNG, JPEG, WebP, or GIF header bytes without decoding full pixels. Raises an error for empty, truncated, or unrecognized buffers.
}

@defproc[(normalize-public-url [raw-url string?]) normalized-url?]{
Validates a public HTTP(S) URL, removes common tracking query parameters (@tt{utm_*}, @tt{fbclid}, @tt{gclid}, @tt{ref}) and fragments, and rejects non-HTTP(S) schemes or local/private hosts (@tt{localhost}, @tt{127.0.0.1}, @tt{192.168.*}).
}

@defproc[(classify-match [similarity real?]
                         [source-url (or/c #f string?)]
                         [#:thumbnail-ok? thumbnail-ok? boolean? #t]
                         [#:http-status http-status (or/c #f exact-integer?) #f])
         audited-match?]{
Classifies a reverse visual-search candidate result so reviewers on @hyperlink["https://facelookup.net/"]{Face Lookup} or other search engines can separate verifiable public links from thumbnail-only or unreachable entries.
}
