#lang racket/base

(require "sugar/actions.rkt"
         "sugar/attributes.rkt")

(provide (all-from-out "sugar/actions.rkt"
                       "sugar/attributes.rkt")
         datastar-version
         datastar-cdn-url
         datastar-cdn-map-url
         datastar-rocket-cdn-url
         datastar-rocket-cdn-map-url)

(define datastar-version "v1.0.5")

(define (bundle-url file)
  (string-append "https://cdn.jsdelivr.net/gh/starfederation/datastar@"
                 datastar-version
                 "/bundles/"
                 file))

(define datastar-cdn-url (bundle-url "datastar.js"))
(define datastar-cdn-map-url (bundle-url "datastar.js.map"))
(define datastar-rocket-cdn-url (bundle-url "datastar-rocket.js"))
(define datastar-rocket-cdn-map-url (bundle-url "datastar-rocket.js.map"))
