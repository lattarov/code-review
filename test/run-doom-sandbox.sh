#!/usr/bin/env bash
# Runs in `emacs -Q --batch' with only the packages Doom built.
# Usage: test/run-doom-sandbox.sh [buttercup args...]
set -euo pipefail

HERE="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." &>/dev/null && pwd)"
EMACS="${EMACS:-emacs}"
EMACSDIR="${EMACSDIR:-$HOME/.config/emacs}"
version="$("$EMACS" --batch -Q --eval '(princ emacs-version)' | cut -d. -f1,2)"
BUILD="${EMACSDIR}/.local/straight/build-${version}"
[[ -d "$BUILD" ]] || {
    echo "run-doom-sandbox: no Doom package build dir at $BUILD" >&2
    exit 1
}

load_path=()
for dir in "$BUILD"/*/; do
    # the copy Doom built must not shadow this checkout
    [[ "$(basename "$dir")" == code-review ]] && continue
    load_path+=(-L "${dir%/}")
done

sandbox="$(mktemp -d)"
trap 'rm -rf "$sandbox"' EXIT

"$EMACS" --batch -Q -L "$HERE" "${load_path[@]}" \
    --eval "(setq user-emacs-directory \"${sandbox}/\" code-review-db-database-file \"${sandbox}/code-review.sqlite\" code-review-log-file \"${sandbox}/code-review.log\")" \
    -L "$HERE/test" -l buttercup -f buttercup-run-discover "$HERE/test" "$@"
