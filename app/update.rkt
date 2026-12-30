#lang racket/base

;; Fail-closed update client for burin. The trust root lives in
;; shared/update.rktd (feed URL, key id, public key) so rotating the key is
;; a data change, not a code change. Until scripts/update-keys.sh pins a key
;; every entry point raises: an unpinned client must not fetch anything.

(require racket/file
         racket/runtime-path
         glaze/update
         glaze/managed-update)

(define-runtime-path config-path "../shared/update.rktd")
(define-runtime-path shared-dir "../shared")

;; Keep equal to VERSION and info.rkt; `raco glaze check-release-version
;; --carrier VERSION` does not read this file, so bump it with the rest.
(define current-version "0.1.0")

(define (read-config)
  (call-with-input-file config-path read))

;; The public key file the config names, resolved relative to shared/.
;; #f until scripts/update-keys.sh pins one.
(define (public-key-path)
  (and (hash-ref (read-config) 'public-key #f)
       (build-path shared-dir (hash-ref (read-config) 'public-key))))

(define (trust-root-configured?)
  (define cfg (read-config))
  (and (hash-ref cfg 'feed-url #f)
       (hash-ref cfg 'key-id #f)
       (let ([key (public-key-path)])
         (and key (file-exists? key)))))

(define (platform)
  (case (system-type 'os)
    [(macosx) 'macos]
    [(windows) 'windows]
    [else 'linux]))

(define (architecture)
  (if (equal? (system-type 'arch) 'aarch64) 'arm64 'x64))

(define (update-config #:rollout-bucket [bucket 0])
  (unless (trust-root-configured?)
    (error 'update
           "the update trust root is not configured; run scripts/update-keys.sh and fill feed-url in shared/update.rktd"))
  (define cfg (read-config))
  (updater-config (hash-ref cfg 'application-id)
                  current-version
                  (string->symbol (hash-ref cfg 'channel "stable"))
                  (platform)
                  (architecture)
                  (public-key-path)
                  (hash-ref cfg 'key-id)
                  bucket
                  (* 512 1024 1024)))

;; Returns a controller in its initial state; the caller starts the check
;; and polls `managed-updater-state` on its own schedule.
(define (make-updater download-dir #:rollout-bucket [bucket 0])
  (make-managed-updater (update-config #:rollout-bucket bucket)
                        (hash-ref (read-config) 'feed-url)
                        download-dir))

(provide trust-root-configured?
         update-config
         make-updater)