## R CMD check results

- `R CMD check --as-cran --no-manual otargen_3.0.0.tar.gz`: 0 errors, 0 warnings, 0 notes (R 4.5.3, Linux x86_64).
- The package manual was not built because this environment does not provide a working LaTeX installation.
- `devtools::test()` against the live Open Targets Platform 26.12 endpoint: 101 passes, 0 failures, 0 warnings, 0 skips.

## Submission notes

This is a major release updating `otargen` for the Open Targets Platform 26.12 GraphQL schema. The update migrates pagination and changed GraphQL fields, centralizes endpoint configuration, and raises GraphQL errors instead of returning misleading empty results. `gwasCredibleSet()` and `overlapInfoForStudy()` now use the Platform GraphQL API rather than the retired Genetics endpoint. `chemblQuery()`, `clinVarQuery()` and `europePMCQuery()` now use zero-based page indices instead of cursor pagination.

The package was tested against the live API as well as by `R CMD check`. The interface and some returned columns change as described in `NEWS.md`.
