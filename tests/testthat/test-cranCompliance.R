# CRAN policy: at most 2 cores by default, and console output must be
# suppressible.
blood <- function() {
  new("CytoCrunch", sampleName = "Blood3k",
      inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv", package = "CytoCrunch"))
}

test_that("runUwot and applyEmbeddingModel use 2 threads by default", {
  skip_if(utils::packageVersion("uwot") < "0.2.0", "needs uwot >= 0.2.0")
  obj <- runUwot(blood(), runID = "U1", nNeighbors = 10)
  expect_equal(getEmbeddingInfo(obj, "U1")$threadsUsed, 2L)

  f <- tempfile(fileext = ".rds")
  saveEmbeddingModel(obj, "U1", f)
  obj <- applyEmbeddingModel(obj, f, runID = "A1")
  expect_equal(getEmbeddingInfo(obj, "A1")$threadsUsed, 2L)
})

# Record the thread counts performEmbedding() hands to EmbedSOM
embeddingThreads <- function(method, ...) {
  seen <- new.env()
  realSOM <- EmbedSOM::SOM
  realEmbed <- EmbedSOM::EmbedSOM
  realCoords <- EmbedSOM::uwotCoords
  testthat::local_mocked_bindings(
    SOM = function(..., threads = 0) {
      seen$som <- threads
      realSOM(..., threads = threads)
    },
    EmbedSOM = function(..., threads = 0) {
      seen$embed <- threads
      realEmbed(..., threads = threads)
    },
    uwotCoords = function(...) {
      seen$uwot <- list(...)$n_threads
      realCoords(...)
    },
    .package = "EmbedSOM"
  )
  performEmbedding(blood(), runID = "E", method = method, fjSeed = 1, fjXdim = 5,
                   fjYdim = 5, fjRLEN = 2, fjK = 10, fjAdjust = 0, fjSmooth = 0,
                   fjUmap.Dist = 0.5, fjMapSize = 300, ...)
  seen
}

test_that("performEmbedding uses 2 threads by default", {
  skip_if_not_installed("EmbedSOM")
  som <- embeddingThreads("embedsom")
  expect_equal(som$som, 2)
  expect_equal(som$embed, 2)
  expect_equal(embeddingThreads("umap")$uwot, 2)
})

test_that("performEmbedding honours nThreads", {
  skip_if_not_installed("EmbedSOM")
  som <- embeddingThreads("embedsom", nThreads = 1)
  expect_equal(som$som, 1)
  expect_equal(som$embed, 1)
  expect_equal(embeddingThreads("umap", nThreads = 1)$uwot, 1)
})

test_that("missing parameter and stain names are reported with message()", {
  obj <- blood()
  obj@parameterNames <- list()
  expect_message(expect_null(getParNames(obj)), "Parameter Names: None detected")
  expect_message(expect_null(getStainNames(obj)), "Stain Names: None detected")
  expect_output(suppressMessages(getParNames(obj)), NA)
  expect_output(suppressMessages(getStainNames(obj)), NA)
})

# A clustered and embedded object without running an embedding
plottable <- function() {
  obj <- blood()
  n <- nrow(obj@inputCSV$X)
  cl <- new("ClusteringClass", runID = "C1", method = "manual",
            result = list(clusters = rep(1:3, length.out = n)))
  dr <- new("DimRedClass", runID = "E1", method = "manual",
            result = list(reducedData = obj@inputCSV$X[, 1:2]))
  obj@clusteringList <- list(cl)
  obj@dimReductionList <- list(dr)
  obj
}

# Number of pages drawn on a fresh device while evaluating expr
pagesDrawn <- function(expr) {
  pages <- 0L
  old <- getHook("before.grid.newpage")
  setHook("before.grid.newpage", function() pages <<- pages + 1L, "replace")
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    setHook("before.grid.newpage", old, "replace")
  })
  force(expr)
  pages
}

test_that("show = FALSE returns the embedding plot without drawing it", {
  skip_if_not_installed("ggplot2")
  obj <- plottable()
  p <- NULL
  expect_equal(pagesDrawn(p <- plotEmbeddingWithClusters(obj, "E1", "C1", show = FALSE)), 0L)
  expect_s3_class(p, "ggplot")
  expect_equal(pagesDrawn(plotEmbeddingWithClusters(obj, "E1", "C1")), 1L)
})

test_that("show = FALSE stores the comparison plot without drawing it", {
  skip_if_not_installed("ggplot2")
  obj <- plottable()
  res <- NULL
  expect_equal(pagesDrawn(res <- plotClusterMarkerComparison(obj, "C1", 1, show = FALSE)), 0L)
  expect_length(res@plotList, 1)
  expect_equal(pagesDrawn(plotClusterMarkerComparison(obj, "C1", 1)), 1L)
})

test_that("show = FALSE stores the heatmap without drawing it", {
  skip_if_not_installed("pheatmap")
  obj <- plottable()
  res <- NULL
  expect_equal(pagesDrawn(res <- plotClusterHeatmap(obj, "C1", show = FALSE)), 0L)
  expect_s3_class(res@plotList[[1]]@plotObject, "pheatmap")
  expect_equal(pagesDrawn(plotClusterHeatmap(obj, "C1")), 1L)
  # pheatmap's own silent argument keeps working
  expect_equal(pagesDrawn(plotClusterHeatmap(obj, "C1", silent = TRUE)), 0L)
  expect_equal(pagesDrawn(plotClusterHeatmap(obj, "C1", show = FALSE, silent = FALSE)), 0L)
})

test_that("show = FALSE returns the merged plot without drawing it", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("gridExtra")
  obj <- plottable()
  other <- obj
  other@sampleName <- "Copy"
  merged <- mergeCytoCrunchObjects(
    list(
      { obj@clusteringList[[1]]@runID <- "E1"; obj },
      { other@clusteringList[[1]]@runID <- "E1"; other }
    ), c("E1", "E1"))
  g <- NULL
  expect_equal(pagesDrawn(g <- plotMergedEmbeddings(merged, show = FALSE)), 0L)
  expect_s3_class(g, "gtable")
  expect_equal(pagesDrawn(plotMergedEmbeddings(merged)), 1L)
})
