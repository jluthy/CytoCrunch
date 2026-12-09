## Submission

This is a resubmission of a new package (version 0.3.1).

Changes in response to the review of 0.3.0:

* Console output: `print()` messages in `getParNames()` and `getStainNames()`
  are now `message()`. All plot functions gained `show = TRUE`, so drawing
  can be turned off.
* Cores: every function with threading now defaults to 2 threads, including
  `performEmbedding()`, which previously used all cores.

## Test environments

* local macOS (Tahoe, aarch64), R 4.5.2: `R CMD check --as-cran --run-donttest`,
  with `_R_CHECK_EXAMPLE_TIMING_CPU_TO_ELAPSED_THRESHOLD_` and
  `_R_CHECK_TEST_TIMING_CPU_TO_ELAPSED_THRESHOLD_` set to 2.5 to confirm that
  examples and tests stay within 2 cores
* win-builder, R-devel (2026-11-17 r90926 ucrt), Windows Server 2022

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
