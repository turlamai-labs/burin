#!/usr/bin/env bash
# Build and sign update-manifest.json for a burin release: one self-contained
# signed wrapper whose Ed25519 signature covers the exact payload bytes.
#
#   scripts/make-update-manifest.sh <tag> <dist-dir> <key.pem> [key-id]
#
#   <tag>      release tag, e.g. v0.1.0 (must match VERSION)
#   <dist>     directory holding the release artifacts:
#                burin-<ver>-macos-arm64.zip   burin-<ver>-macos-x64.zip
#                burin-<ver>-windows-x64.zip   burin-<ver>-windows-x64.msi
#                burin-<ver>-linux-x64.tar.gz
#   <key.pem>  Ed25519 private key PEM (CI: the UPDATE_ED25519_PRIVATE_KEY
#              secret written to RUNNER_TEMP). Never lives in the repository.
#   <key-id>   optional; defaults to the id pinned in shared/update.rktd
#
# Release guard: the signing key must be the one pinned in
# shared/update-public.pem and the key id must match the pin, or every
# client would reject the feed.
set -euo pipefail

TAG="${1:?usage: make-update-manifest.sh <tag> <dist-dir> <key.pem> [key-id]}"
DIST="${2:?usage: make-update-manifest.sh <tag> <dist-dir> <key.pem> [key-id]}"
KEY="${3:?usage: make-update-manifest.sh <tag> <dist-dir> <key.pem> [key-id]}"
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERSION="${TAG#v}"
FILE_VERSION="$(cat "$ROOT/VERSION")"
[[ "$VERSION" == "$FILE_VERSION" ]] || {
  echo "error: tag $TAG does not match VERSION '$FILE_VERSION'" >&2; exit 1; }
[[ -f "$KEY" ]] || { echo "error: missing signing key $KEY" >&2; exit 1; }
LOWER="$(printf '%s' "burin" | tr '[:upper:]' '[:lower:]')"
[[ -f "$ROOT/shared/update-public.pem" ]] || {
  echo "error: shared/update-public.pem is missing; run scripts/update-keys.sh" >&2; exit 1; }

BASE_URL="${RELEASE_ASSET_BASE_URL:-https://github.com/${GITHUB_REPOSITORY:?set GITHUB_REPOSITORY or RELEASE_ASSET_BASE_URL}/releases/download/$TAG}"

for artifact in "$DIST/$LOWER-$VERSION-macos-arm64.zip" \
                "$DIST/$LOWER-$VERSION-macos-x64.zip" \
                "$DIST/$LOWER-$VERSION-windows-x64.zip" \
                "$DIST/$LOWER-$VERSION-windows-x64.msi" \
                "$DIST/$LOWER-$VERSION-linux-x64.tar.gz"; do
  [[ -f "$artifact" ]] || { echo "error: missing $artifact" >&2; exit 1; }
done

SCRIPT="$(mktemp "${TMPDIR:-/tmp}/glaze-manifest-XXXXXX.rkt")"
trap 'rm -f "$SCRIPT"' EXIT

cat > "$SCRIPT" <<'RKT'
#lang racket/base
;; args: <app-name> <version> <base-url> <dist-dir> <root> <key-path> [key-id]
(require glaze/update
         glaze/signing
         (only-in glaze/private/ed25519-public read-public-key-components)
         racket/file
         racket/format
         racket/list
         racket/string
         racket/system)

(define (arg n) (vector-ref (current-command-line-arguments) n))
(define app-name (arg 0))
(define version (arg 1))
(define base-url (arg 2))
(define dist (path->complete-path (arg 3)))
(define root (path->complete-path (arg 4)))
(define key-path (path->complete-path (arg 5)))
(define config (call-with-input-file (build-path root "shared" "update.rktd") read))
(define app-id (hash-ref config 'application-id))
(define pinned-id (hash-ref config 'key-id))
(define key-id (if (and (= 7 (vector-length (current-command-line-arguments)))
                        (not (string=? (arg 6) "")))
                   (arg 6)
                   pinned-id))
(unless (and (string? key-id) (string? pinned-id) (string=? key-id pinned-id))
  (raise-arguments-error 'make-update-manifest
         "the key id must be a string equal to the key id pinned in shared/update.rktd"
         "given" key-id "pinned" pinned-id))

;; Release guard: the private key signing the feed must pair with the
;; public key the application pins. The public half is derived with the
;; OpenSSL 3 CLI (the same binary that signs).
(define-values (pinned-public _)
  (read-public-key-components (build-path root "shared" "update-public.pem")))
(define openssl (or (openssl-path)
                    (error 'make-update-manifest
                           "OpenSSL 3 is required to derive the signing key's public half")))
(define signing-public
  (let ([der (make-temporary-file "glaze-signing-pub-~a")]
        [err-file (make-temporary-file "glaze-signing-err-~a")])
    (dynamic-wind
     void
     (lambda ()
       (define out (open-output-file der #:exists 'replace))
       (define err (open-output-file err-file #:exists 'replace))
       (define-values (proc _in _out _err)
         (subprocess out #f err openssl
                     "pkey" "-in" (path->string key-path) "-pubout" "-outform" "DER"))
       (close-output-port out)
       (close-output-port err)
       (subprocess-wait proc)
       (unless (zero? (subprocess-status proc))
         (error 'make-update-manifest
                "openssl pkey -pubout failed: ~a" (file->string err-file)))
       (define-values (public _der) (read-public-key-components der))
       public)
     (lambda ()
       (delete-file der)
       (delete-file err-file)))))
(unless (equal? pinned-public signing-public)
  (error 'make-update-manifest "signing key does not match shared/update-public.pem"))

(define (artifact platform architecture file installer)
  (define path (build-path dist file))
  (unless (file-exists? path)
    (error 'make-update-manifest "missing installer: ~a" path))
  (update-artifact platform architecture
                   (string-append base-url "/" file)
                   (string-downcase (sha256-file path))
                   (file-size path)
                   installer
                   '()
                   #f
                   'app))

(define (asset platform arch ext)
  (string-append (string-downcase app-name) "-" version "-" platform "-" arch "." ext))

(define (published-at)
  (define d (seconds->date (current-seconds) #f))
  (define (p2 n) (~r n #:min-width 2 #:pad-string "0"))
  (format "~a-~a-~aT~a:~a:~aZ"
          (date-year d) (p2 (date-month d)) (p2 (date-day d))
          (p2 (date-hour d)) (p2 (date-minute d)) (p2 (date-second d))))

(define manifest
  (update-manifest app-id version 1 'stable (published-at) "0.0.0" #f #t 100
                   (list (artifact 'macos 'arm64 (asset "macos" "arm64" "zip") 'zip)
                         (artifact 'macos 'x64 (asset "macos" "x64" "zip") 'zip)
                         (artifact 'windows 'x64 (asset "windows" "x64" "zip") 'zip)
                         (artifact 'windows 'x64 (asset "windows" "x64" "msi") 'msi)
                         (artifact 'linux 'x64 (asset "linux" "x64" "tar.gz") 'tar.gz))))

(define out-path (build-path dist "update-manifest.json"))
(call-with-output-file out-path
  #:exists 'truncate/replace
  (lambda (out)
    (write-signed-update-manifest manifest key-path key-id out)))
(printf "manifest: ~a (~a artifacts, key-id ~a)\n"
        out-path (length (update-manifest-artifacts manifest)) key-id)
RKT

racket "$SCRIPT" "burin" "$VERSION" "$BASE_URL" "$DIST" "$ROOT" "$KEY" "${4:-}"