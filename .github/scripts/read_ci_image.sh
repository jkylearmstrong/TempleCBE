#!/usr/bin/env bash
# Prints "ref=<image>" for $GITHUB_OUTPUT from .github/ci-image, the single copy of the pinned CI
# image. Fails when the file does not hold exactly one image pinned by tag and digest, or when a
# workflow hard-codes a templecbe-ci tag or digest instead of using the ci_image job's output.
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
file="$root/.github/ci-image"

mapfile -t refs < <(grep -v '^[[:space:]]*#' "$file" | sed 's/[[:space:]]//g' | grep -v '^$' || true)
if [ "${#refs[@]}" -ne 1 ]; then
  echo "::error file=.github/ci-image::expected exactly one image line, found ${#refs[@]}" >&2
  exit 1
fi
ref="${refs[0]}"
if ! [[ "$ref" =~ ^ghcr\.io/[a-z0-9._-]+/templecbe-ci:[0-9]{8}@sha256:[0-9a-f]{64}$ ]]; then
  echo "::error file=.github/ci-image::not a dated tag pinned by digest: $ref" >&2
  exit 1
fi

# a second copy anywhere in the workflows would drift from this file again
if hits=$(grep -nE 'templecbe-ci(:[0-9]{8}|@sha256:)' "$root"/.github/workflows/*.y*ml); then
  echo "::error::workflows hard-code the CI image; use needs.ci_image.outputs.ref instead:" >&2
  echo "$hits" >&2
  exit 1
fi

echo "ref=$ref"
