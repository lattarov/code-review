#!/usr/bin/env bash
# Runs in `emacs -Q --batch' with only the packages Doom built.
# Usage: test/run-doom-sandbox.sh [test|compile|checkdoc] [buttercup args...]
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

AZDO_CORE_DIR="${AZDO_CORE_DIR:-$HERE/../azdo-core}"
[[ -f "$AZDO_CORE_DIR/azdo-core.el" ]] || {
    echo "run-doom-sandbox: no azdo-core.el in $AZDO_CORE_DIR" >&2
    echo "  clone azdo-core next to code-review, or set AZDO_CORE_DIR" >&2
    exit 1
}
AZDO_CORE_DIR="$(cd -- "$AZDO_CORE_DIR" && pwd)"

load_path=(-L "$AZDO_CORE_DIR")
for dir in "$BUILD"/*/; do
    # the copies Doom built must not shadow these checkouts
    [[ "$(basename "$dir")" == code-review ]] && continue
    [[ "$(basename "$dir")" == azdo-core ]] && continue
    load_path+=(-L "${dir%/}")
done

sandbox="$(mktemp -d)"
trap 'rm -rf "$sandbox"' EXIT

cmd="${1:-test}"
shift || true

common=(--batch -Q -L "$HERE" "${load_path[@]}"
    --eval "(setq user-emacs-directory \"${sandbox}/\" code-review-db-database-file \"${sandbox}/code-review.sqlite\" code-review-log-file \"${sandbox}/code-review.log\" azdo-core-az-program \"code-review-azdo-tests-must-not-run-az\")")

case "$cmd" in
test)
    "$EMACS" "${common[@]}" -L "$HERE/test" -l buttercup -f buttercup-run-discover "$HERE/test" "$@"
    ;;
compile)
    "$EMACS" "${common[@]}" \
        --eval '(setq byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (concat (file-name-sans-extension f) ".elc-sandbox")))' \
        -f batch-byte-compile "$HERE"/code-review-azdo*.el
    rm -f "$HERE"/*.elc-sandbox
    ;;
checkdoc)
    for f in "$HERE"/code-review-azdo*.el; do
    "$EMACS" "${common[@]}" --eval "(require 'checkdoc)" --eval "(with-current-buffer (find-file-noselect \"$f\") (let ((checkdoc-diagnostic-buffer \"*cd*\")) (checkdoc-current-buffer t)) (when (get-buffer \"*cd*\") (princ (with-current-buffer \"*cd*\" (buffer-string)))))"
    done
    ;;
*)
    echo "usage: $0 [test|compile|checkdoc]" >&2
    exit 2
    ;;
esac
