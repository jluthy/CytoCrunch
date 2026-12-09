## Submission

This is a resubmission of a new package (version 0.3.1).

Changes in response to the review of 0.3.0:

* Console output: `print()` messages in `getParNames()` and `getStainNames()`
  are now `message()`. All plot functions gained `show = TRUE`, so drawing
  can be turned off.
* Cores: every function with threading now defaults to 2 threads, including
  `performEmbedding()`, which previously used all cores.

## Test environments

* local macOS (Tahoe, aarch64), R 4.5.2: `R CMD check --as-cran`
* Ubuntu Linux (rocker/r-ver, current R release), without Bioconductor packages
  installed: `R CMD check --as-cran` (FlowSOM tests skip cleanly)
* win-builder, R-devel (2026-11-12 r90881 ucrt), Windows Server 2022

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.
* "Possibly misspelled words" (Cytometry, embeddings) are correct terms:
  flow cytometry, dimensionality-reduction embeddings.

## Notes for the reviewer

* `FlowSOM` is listed in `Suggests`. It is distributed through Bioconductor,
  not CRAN. Every use of `FlowSOM` is guarded by `requireNamespace()`, and the
  tests and examples skip when it is not installed. The alternative clustering
  method (`method = "SOM"`) needs only `EmbedSOM`, which is on CRAN.
