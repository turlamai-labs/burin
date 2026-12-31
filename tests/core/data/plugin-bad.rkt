#lang racket/base
;; A fixture plugin that fails on activation, so the loader's failure path is
;; tested rather than assumed.
(provide activate)

(define (activate ctx)
  (error 'plugin-bad "this plugin always fails"))
