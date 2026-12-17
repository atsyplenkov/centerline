_default:
    just --list

# Format R code
fmt:
    air format .

# Run jarl linter
lint:
    jarl check R tests

# Update R documentation
docs:
    Rscript -e "devtools::document()"

# Build and test the R package
test: (_build "check" "--as-cran" "--no-manual")

install: (_build "INSTALL")

[positional-arguments]
_build +args:
    #!/usr/bin/env bash
    set -euo pipefail
    tmp="$(mktemp -d)"
    trap 'rm -rf "$tmp"' EXIT
    repo="$(pwd)"
    cd "$tmp"
    R CMD build "$repo"
    R CMD "$@" centerline_*.tar.gz
