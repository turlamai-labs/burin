#!/usr/bin/env bash
# Generate the Ed25519 keypair that signs burin update manifests and pin the
# public half into the project. The private key is a one-shot artifact
# OUTSIDE the repository: vault it, store it as the repository secret, then
# delete it.
#
#   scripts/update-keys.sh [key-id]
#
# Rotating means: run with a new key id, ship a release that trusts the new
# key, then sign with it. Never remove the old key before that release.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
NAME="$(basename "$ROOT")"
KEY_ID="${1:-${GLAZE_UPDATE_KEY_ID:-$NAME-$(date +%Y-%m)}}"
OUT="${TMPDIR:-/tmp}/$NAME-update-keys"

if [[ -f "$OUT/private.pem" ]]; then
  echo "error: $OUT/private.pem already exists; vault and delete it first (rotation: pass a new key id after removing it)" >&2
  exit 1
fi

raco glaze updater-keygen --out "$OUT" --pin-config "$ROOT/shared/update.rktd" --key-id "$KEY_ID"

echo
echo "Private key (one-shot, vault and delete): $OUT/private.pem"
echo "Store its PEM text as the repository secret UPDATE_ED25519_PRIVATE_KEY:"
echo "  gh secret set UPDATE_ED25519_PRIVATE_KEY --repo <org>/<repo> < $OUT/private.pem"
echo "Pinned: shared/update.rktd (key-id, public-key) and shared/update-public.pem."
echo "Now fill feed-url in shared/update.rktd."