## Test environments

- macOS Tahoe 26.7.4 (arm64), R 4.6.2, local
- Ubuntu 26.04.1 LTS (x86_64), R 4.6.2, GitHub Actions (before the NEWS update)

## R CMD check results

0 errors | 0 warnings | 0 notes

Both environments ran `R CMD check --as-cran` on built source packages.
Tests, vignette rebuilding, and PDF and HTML manual checks passed.

## Changes since 1.1.4

- Removed a second, identical definition of `set_qoi()`. The public API
  and results are unchanged.
- Replaced a broken link in the FAQ with a link to the PHP randomizer source.

## Reverse dependencies

CRAN listed no reverse dependencies for projoint on 2026-12-23.
