#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# Main Class Definition
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#' @title The CytoCrunch Class
#' @description
#' The CytoCrunch object is a representation of a gated population of cells that
#' are exported from a FlowJo plugin process. These files loaded into the object
#' can be either .fcs files or .csv files containing expression data from a flow
#' cytometery experiment. The object stores metadata as well as representations
#' of low-dimensional data from clustering or dimensionality reductions methods.
#'
#' Each CytoCrunch object has a number of slots which store information. Key
#' slots to access are listed below.
#'
#' @slot sampleName The unique sample name for the selected file
#' @slot inputCSV The expression matrix exported from FlowJo
#' @slot parameterNames The metadata for parameter and stain names
#' @slot flowFrameFJ The expression matrix stored as flowFrame
#' @slot clusteringList A list of ClusteringClass objects
#' @slot dimReductionList A list of DimRedClass objects
#' @slot batchCorrectionList A list of BatchCorrectionClass objects
#' @docType class
#' @name CytoCrunch-class
setClass("CytoCrunch",
         slots = list(
           sampleName = "character",
           inputCSV = "list",
           parameterNames = "list",
           flowFrameFJ = "ANY",
           clusteringList = "list",
           dimReductionList = "list",
           batchCorrectionList = "list",
           plotList = "list"
         ),
         prototype = list(
           sampleName = "SampleName",
           inputCSV = list(X = matrix(),
                           eventNumbers = matrix()
           ),
           parameterNames = list(fjParNames = NULL,
                                 fjStainNames = NULL
           ),
           flowFrameFJ = list(ffFJ=list()
           ),
           clusteringList = list(),
           dimReductionList = list(),
           batchCorrectionList = list(),
           plotList = list()
         )
)
#' @rdname CytoCrunch-class
#' @export
#' @docType class
#' @name CytoCrunch
#' @aliases CytoCrunch
#' @format An object of class \code{CytoCrunch} is a list of slots that store information about the sample, expression data, and results of clustering and dimensionality reduction methods.
#' Initialize an empty plotList when creating a new CytoCrunch object
#' @param .Object The new object (supplied by \code{new()})
#' @param sampleName A name for the sample
#' @param inputCSVFilePath Path to the CSV exported from FlowJo or SeqGeq
#' @param ... Passed on to the next \code{initialize} method
#' @aliases initialize,CytoCrunch-method
setMethod("initialize", "CytoCrunch",
          function(.Object, sampleName, inputCSVFilePath, ...) {
            # Call the parent class's initialize method to set up slots
            callNextMethod(.Object, ...)
            # Assign the sampleName to the new CytoCrunch object
            .Object@sampleName <- sampleName
            # Load the FlowJo CSV data
            .Object <- loadFlowJoCSV(.Object, inputCSVFilePath)
            .Object@clusteringList <- list()
            .Object@dimReductionList <- list()
            .Object@plotList <- list()

            return(.Object)

})
#######################################################################
##         Load a file from single csv file     ##
#######################################################################
#' @title Load data into CytoCrunch object
#' @description Reads a CSV exported by a FlowJo or SeqGeq plugin process. The
#'   identifier columns \code{EventNumberDP} (FlowJo) and \code{CellId} (SeqGeq)
#'   are removed from the expression matrix when present and stored separately
#'   as \code{inputCSV$eventNumbers} and \code{inputCSV$cellIds}. All remaining
#'   columns must be numeric.
#' @return Returns the newly created object
#' @param object A CytoCrunch object
#' @param csvPath The path to the exported csv file from FlowJo
#' @param eventNumber The column name for FlowJo event numbers
#'   (default \code{"EventNumberDP"}). The SeqGeq \code{CellId} column is always
#'   handled as well.
#' @importFrom data.table fread
#' @importFrom data.table :=
#' @examples
#' path <- system.file("extdata", "Blood3k.ExtNode.csv", package = "CytoCrunch")
#' myobject <- new("CytoCrunch", sampleName = "Blood3k", inputCSVFilePath = path)
#' dim(myobject@inputCSV$X)
#' @docType methods
#' @export
setGeneric("loadFlowJoCSV", function(object, csvPath, eventNumber = "EventNumberDP") {
  standardGeneric("loadFlowJoCSV")
})
#' @rdname loadFlowJoCSV
setMethod("loadFlowJoCSV",
          "CytoCrunch",
          function(object, csvPath, eventNumber = "EventNumberDP") {
            data <- data.table::fread(csvPath, check.names = FALSE)
            names(data) <- trimws(names(data))

            # Pull out the ID columns (FlowJo: EventNumberDP, SeqGeq: CellId)
            takeId <- function(col) {
              if (col %in% names(data)) {
                ids <- matrix(data[[col]], ncol = 1, dimnames = list(NULL, col))
                data.table::set(data, j = col, value = NULL)
                ids
              } else {
                matrix(numeric(0), nrow = nrow(data), ncol = 0)
              }
            }
            eventNumbers <- takeId(eventNumber)
            cellIds <- if (identical(eventNumber, "CellId")) matrix(numeric(0), nrow = nrow(data), ncol = 0) else takeId("CellId")
            if (ncol(eventNumbers) == 0 && ncol(cellIds) == 0) {
              warning("Neither '", eventNumber, "' nor 'CellId' column found in the provided CSV. ",
                      "Event IDs will be left empty.", call. = FALSE)
            }

            # Expression columns must all be numeric
            if (ncol(data) == 0) stop("The CSV has no expression columns.", call. = FALSE)
            nonNumeric <- names(data)[!vapply(data, is.numeric, logical(1))]
            if (length(nonNumeric) > 0) {
              stop("Non-numeric column(s) in the CSV: ", paste(nonNumeric, collapse = ", "),
                   ". CytoCrunch expects numeric expression data.", call. = FALSE)
            }

            # Extracting parameter and stain names
            colNames <- names(data)
            parNames <- sapply(colNames, function(x) unlist(strsplit(x, " :: "))[1])
            stNames <- sapply(colNames, function(x) {
              parts <- unlist(strsplit(x, " :: "))
              if(length(parts) > 1) parts[2] else NA
            })

            object@parameterNames <- list(fjParNames = parNames, fjStainNames = stNames)
            object@inputCSV <- list(X = as.matrix(data),
                                    eventNumbers = eventNumbers,
                                    cellIds = cellIds)

            return(object)
          }
)
#######################################################################
##         Perform Clustering     ##
#######################################################################
#' @title Perform clustering on the data
#' @return Returns the CytoCrunch object with the new ClusteringClass object added
#' @param object A CytoCrunch object
#' @param runID A unique identifier for this run
#' @param method The clustering method: \code{"FlowSOM"} (needs the
#'   Bioconductor package FlowSOM) or \code{"SOM"} (a self-organising map from
#'   EmbedSOM followed by Ward hierarchical clustering of the SOM nodes; needs
#'   only EmbedSOM, which is on CRAN). The two methods do not give identical
#'   labels.
#' @param k The number of clusters to create
#' @param xdim,ydim Dimensions of the SOM grid (\code{"SOM"} only, default 10)
#' @param rlen Number of SOM training rounds (\code{"SOM"} only, default 10)
#' @param seed Optional random seed (\code{"SOM"} only)
#' @param ... Additional arguments to pass to the method
#' @examples
#' \donttest{
#' if (requireNamespace("EmbedSOM", quietly = TRUE)) {
#'   blood <- new("CytoCrunch", sampleName = "Blood3k",
#'                inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv",
#'                                               package = "CytoCrunch"))
#'   blood <- performClustering(blood, runID = "C1", method = "SOM", k = 10, seed = 1)
#' }
#' }
#' @docType methods
#' @export
setGeneric("performClustering", function(object, runID, method = "FlowSOM", k = NULL, ...) {
  standardGeneric("performClustering")
})
#' @rdname performClustering
setMethod("performClustering",
          "CytoCrunch",
          function(object, runID = "808", method = "FlowSOM", k = NULL,
                   xdim = 10, ydim = 10, rlen = 10, seed = NULL, ...) {

            if (identical(method, "Phenograph")) {
              stop("Clustering method 'Phenograph' is not implemented yet.", call. = FALSE)
            }
            if (!method %in% c("FlowSOM", "SOM")) {
              stop("Unknown clustering method '", method, "'. Supported: 'FlowSOM', 'SOM'.",
                   call. = FALSE)
            }
            if (method == "FlowSOM") {
              .requireSuggested("FlowSOM", "FlowSOM clustering",
                                paste0("It is a Bioconductor package: BiocManager::install(\"FlowSOM\"). ",
                                       "Or use method = \"SOM\", which only needs EmbedSOM."))
            }
            if (is.null(k)) stop("'k' (number of clusters) is required.", call. = FALSE)

            # Create a new ClusteringClass for this run
            clusteringObj <- new("ClusteringClass")
            clusteringObj@runID <- runID
            clusteringObj@method <- method
            clusteringObj@nClust <- k

            # Perform the clustering based on the method selected
            if (method == "FlowSOM") {
              flowSOMRes <- FlowSOM::ReadInput(object@inputCSV$X, transform = FALSE, scale = FALSE)
              flowSOMRes <- FlowSOM::BuildSOM(flowSOMRes, xdim = 10, ydim = 10)
              flowSOMRes <- FlowSOM::BuildMST(flowSOMRes)
              # Perform meta-clustering (e.g., 10 clusters) on the grid nodes
              metaClusters <- FlowSOM::metaClustering_consensus(flowSOMRes$map$codes, k = k)

              # Get the SOM grid assignment for each data point
              somAssignments <- flowSOMRes$map$mapping[, 1]

              # Map each data point's SOM grid assignment to its meta-cluster
              clusterLabels <- metaClusters[somAssignments]

              # Store the cluster labels for each point
              clusteringObj@result <- list(clusters = clusterLabels)

            } else if (method == "SOM") {
              res <- .clusterSOM(object@inputCSV$X, k = k, xdim = xdim, ydim = ydim,
                                 rlen = rlen, seed = seed)
              clusteringObj@result <- list(clusters = res$clusters)
              clusteringObj@methodSpecificResults <- res[c("codes", "nodeClusters", "mapping",
                                                           "xdim", "ydim")]
            }

            # Add clusteringObj to CytoCrunch object's list of results
            object@clusteringList[[length(object@clusteringList) + 1]] <- clusteringObj

            return(object)
          }
)
#######################################################################
##         Perform Dimensionality Reduction with EmbedSOM     ##
#######################################################################
#' @title Perform dimensionality reduction
#' @return Returns the CytoCrunch object with the new DimRedClass object added
#' @param object A CytoCrunch object
#' @param runID A unique identifier for this run
#' @param method The dimensionality reduction method to use
#' @param ... Additional arguments to pass to the method
#' @param fjSeed Random seed
#' @param fjXdim,fjYdim Dimensions of the SOM grid (\code{"embedsom"})
#' @param fjRLEN Number of SOM training rounds (\code{"embedsom"})
#' @param fjK Number of nearest SOM nodes used by EmbedSOM
#' @param fjAdjust EmbedSOM \code{adjust} parameter
#' @param fjSmooth EmbedSOM \code{smooth} parameter
#' @param fjUmap.Dist UMAP minimum distance (\code{"umap"}, \code{"supervised"})
#' @param fjMapSize Number of landmark points in the random map
#' @param supLabel Name of the label column (\code{"supervised"}); 0 means unlabeled
#' @param fjSuperWeight Weight of the labels (\code{"supervised"})
#' @param nThreads Number of threads (default 2)
#' @examples
#' \donttest{
#' if (requireNamespace("EmbedSOM", quietly = TRUE)) {
#'   blood <- new("CytoCrunch", sampleName = "Blood3k",
#'               inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv",
#'                                              package = "CytoCrunch"))
#'   blood <- performEmbedding(blood, runID = "E1", method = "embedsom",
#'                             fjSeed = 123, fjXdim = 10, fjYdim = 10,
#'                             fjRLEN = 10, fjK = 15, fjAdjust = 0,
#'                             fjSmooth = 0)
#' }
#' }
#' @docType methods
#' @export
setGeneric("performEmbedding", function(object, runID, method = "umap", ...) {
  standardGeneric("performEmbedding")
})
#' @rdname performEmbedding
setMethod("performEmbedding",
          "CytoCrunch",
          function(object, runID, method ="umap", fjSeed, fjXdim, fjYdim, fjRLEN, fjK, fjAdjust, fjSmooth,
                   fjUmap.Dist, fjMapSize, supLabel, fjSuperWeight, nThreads = 2L) {
            if (identical(method, "uwot")) {
              stop("Use runUwot() for method 'uwot'; it keeps the model for Apply on Map.",
                   call. = FALSE)
            }
            .requireSuggested("EmbedSOM", "EmbedSOM-based embeddings")
            nThreads <- .checkThreads(nThreads)

            # Check if input data exists
            if (is.null(object@inputCSV$X) || nrow(object@inputCSV$X) == 0) {
              stop("Input data is empty. Please load data before performing embeddings.")
            }

            # Create a new ClusteringClass for this run
            dimReductionObj <- new("DimRedClass")
            dimReductionObj@runID <- runID
            dimReductionObj@method <- method

            # Use the data matrix from the CytoCrunch object
            tmpRet <- object@inputCSV$X

            # Perform different embeddings based on flags
            if (method == "embedsom") {
              map <- EmbedSOM::SOM(object@inputCSV$X, xdim = fjXdim, ydim = fjYdim, parallel = nThreads > 1, threads = nThreads,
                                   batch = TRUE, rlen = fjRLEN)
            }
            if (method == "tsne") {
              map <- EmbedSOM::RandomMap(object@inputCSV$X, min(fjMapSize, nrow(object@inputCSV$X)), coordsFn = EmbedSOM::tSNECoords(num_threads = nThreads))
            }
            if (method == "umap") {
              map <- EmbedSOM::RandomMap(object@inputCSV$X, min(fjMapSize, nrow(object@inputCSV$X)), coordsFn = EmbedSOM::uwotCoords(min_dist = fjUmap.Dist,
                                                                                                                             n_threads = nThreads))
            }
            if (method == "supervised") {
              tempMat <- as.data.frame(object@inputCSV$X)
              clusterMat <- as.matrix(tempMat[supLabel])
              clusterMat[clusterMat == 0] <- NA
              clusterMat <- as.factor(clusterMat)
              map <- EmbedSOM::RandomMap(tempMat, min(fjMapSize, nrow(object@inputCSV$X)),
                                         coordsFn = EmbedSOM::uwotCoords(uwotFn = uwot::umap,
                                                                         min_dist = fjUmap.Dist,
                                                                         y = clusterMat,
                                                                         target_weight = fjSuperWeight,
                                                                         n_threads = nThreads))
            }

            dimReductionObj@result <- list(reducedData = EmbedSOM::EmbedSOM(data=object@inputCSV$X, map=map, parallel = nThreads > 1,
                                                                      threads = nThreads, k=fjK, adjust=fjAdjust, smooth=fjSmooth))

            # Add clusteringObj to CytoCrunch object's list of results
            object@dimReductionList[[length(object@dimReductionList) + 1]] <- dimReductionObj

            return(object)
          }
)
#######################################################################
##         Plotting     ##
#######################################################################
#' @title Plot an embedding with clusters
#' @description This function plots an embedding with clusters overlaid.
#' @return A ggplot2 object, invisibly
#' @param object A CytoCrunch object
#' @param embeddingRunID The runID of the embedding to plot
#' @param clusteringRunID The runID of the clustering to overlay
#' @param show Draw the plot (default \code{TRUE})
#' @param ... Currently unused
#' @examples
#' \donttest{
#' if (requireNamespace("EmbedSOM", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   blood <- new("CytoCrunch", sampleName = "Blood3k",
#'               inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv",
#'                                              package = "CytoCrunch"))
#'   blood <- performClustering(blood, runID = "C1", method = "SOM", k = 10, seed = 1)
#'   blood <- runUwot(blood, runID = "U1", nThreads = 1)
#'   plotEmbeddingWithClusters(blood, embeddingRunID = "U1", clusteringRunID = "C1")
#' }
#' }
#' @docType methods
#' @export
#' @aliases plotEmbeddingWithClusters
#' @format A ggplot2 object
#' @rdname plotEmbeddingWithClusters
setGeneric("plotEmbeddingWithClusters", function(object, embeddingRunID, clusteringRunID, show = TRUE, ...) {
  standardGeneric("plotEmbeddingWithClusters")
})
#' @rdname plotEmbeddingWithClusters
setMethod("plotEmbeddingWithClusters",
          "CytoCrunch",
          function(object, embeddingRunID, clusteringRunID, show = TRUE, ...) {

            # Find the embedding corresponding to embeddingRunID
            embeddingObj <- NULL
            for (embed in object@dimReductionList) {
              if (embed@runID == embeddingRunID) {
                embeddingObj <- embed
                break
              }
            }
            if (is.null(embeddingObj)) {
              stop("Embedding with the specified runID not found.")
            }

            # Find the clustering corresponding to clusteringRunID
            clusteringObj <- NULL
            for (cluster in object@clusteringList) {
              if (cluster@runID == clusteringRunID) {
                clusteringObj <- cluster
                break
              }
            }
            if (is.null(clusteringObj)) {
              stop("Clustering with the specified runID not found.")
            }

            # Extract the embeddings and cluster labels
            embedding <- embeddingObj@result$reducedData
            clusters <- clusteringObj@result$clusters

            # Ensure the number of rows match
            if (nrow(embedding) != length(clusters)) {
              stop("The number of rows in the embedding and clustering results do not match.")
            }

            # Create a data frame for plotting
            plotDF <- data.frame(X = embedding[, 1], Y = embedding[, 2], cluster = factor(clusters))

            # Plot using ggplot2
            .requireSuggested("ggplot2", "plotting")
            X <- Y <- cluster <- NULL  # column names used by aes(); silences R CMD check
            p <- ggplot2::ggplot(plotDF, ggplot2::aes(x = X, y = Y, color = cluster)) +
              ggplot2::geom_point(alpha = 0.7) +
              ggplot2::ggtitle(paste("Embedding (", embeddingRunID, ") with Clusters (", clusteringRunID, ")", sep = "")) +
              ggplot2::labs(x = "Dim 1", y = "Dim 2") +
              ggplot2::scale_color_discrete(name = "Cluster")

            if (show) print(p)
            invisible(p)
          }
)


#######################################################################
##         Cluster Heatmap     ##
#######################################################################
#' @title Plot a cluster heatmap
#' @description Creates a heatmap of median marker expression per cluster.
#' Rows represent clusters and columns represent markers. The resulting
#' heatmap is stored as a PlotClass object in the CytoCrunch object's plotList.
#' @return Returns the CytoCrunch object with the heatmap appended to plotList
#' @param object A CytoCrunch object
#' @param clusteringRunID The runID of the clustering to visualize
#' @param markers Optional character vector of marker/stain names to include.
#'   Defaults to all markers.
#' @param scale Passed to pheatmap: "row" (default), "column", or "none"
#' @param show Draw the heatmap (default \code{TRUE}). It is stored in plotList
#'   either way.
#' @param ... Additional arguments forwarded to pheatmap::pheatmap()
#' @examples
#' \donttest{
#' if (requireNamespace("EmbedSOM", quietly = TRUE) &&
#'     requireNamespace("pheatmap", quietly = TRUE)) {
#'   blood <- new("CytoCrunch", sampleName = "Blood3k",
#'               inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv",
#'                                              package = "CytoCrunch"))
#'   blood <- performClustering(blood, runID = "C1", method = "SOM", k = 10, seed = 1)
#'   blood <- plotClusterHeatmap(blood, clusteringRunID = "C1")
#' }
#' }
#' @docType methods
#' @export
setGeneric("plotClusterHeatmap", function(object, clusteringRunID, markers = NULL, scale = "row", show = TRUE, ...) {
  standardGeneric("plotClusterHeatmap")
})
#' @rdname plotClusterHeatmap
setMethod("plotClusterHeatmap",
          "CytoCrunch",
          function(object, clusteringRunID, markers = NULL, scale = "row", show = TRUE, ...) {

            .requireSuggested("pheatmap", "plotting a cluster heatmap")

            # Find the clustering corresponding to clusteringRunID
            clusteringObj <- NULL
            for (cluster in object@clusteringList) {
              if (cluster@runID == clusteringRunID) {
                clusteringObj <- cluster
                break
              }
            }
            if (is.null(clusteringObj)) {
              stop("Clustering with the specified runID not found.")
            }

            # Get expression matrix and build marker labels
            exprMat    <- object@inputCSV$X
            stainNames <- object@parameterNames$fjStainNames
            parNames   <- object@parameterNames$fjParNames
            markerLabels <- ifelse(is.na(stainNames), parNames, stainNames)
            colnames(exprMat) <- markerLabels

            # Optionally subset to requested markers
            if (!is.null(markers)) {
              missing <- setdiff(markers, colnames(exprMat))
              if (length(missing) > 0) {
                available <- sort(colnames(exprMat)[!is.na(colnames(exprMat))])
                stop(paste0(
                  "Marker(s) not found: ", paste(missing, collapse = ", "), "\n",
                  "Available markers: ", paste(available, collapse = ", ")
                ))
              }
              exprMat <- exprMat[, markers, drop = FALSE]
            }

            # Compute per-cluster median expression (rows = clusters, cols = markers)
            clusters   <- clusteringObj@result$clusters
            clusterIDs <- sort(unique(clusters))
            clusterMedians <- do.call(rbind, lapply(clusterIDs, function(cl) {
              apply(exprMat[clusters == cl, , drop = FALSE], 2, median)
            }))
            rownames(clusterMedians) <- paste0("Cluster_", clusterIDs)

            # Create heatmap
            heatmapArgs <- list(...)
            if (!show) heatmapArgs$silent <- TRUE
            p <- do.call(pheatmap::pheatmap,
                         c(list(clusterMedians, scale = scale), heatmapArgs))

            # Store in PlotClass and append to plotList
            plotObj <- createPlotClass(runID = clusteringRunID, plotType = "heatmap", plotObject = p)
            object@plotList[[length(object@plotList) + 1]] <- plotObj

            return(object)
          }
)


#######################################################################
##         Load Demo Data     ##
#######################################################################
#' @title Load built-in demo datasets
#' @description Loads all four built-in demo datasets (Blood, LymphNode, Liver,
#'   Spleen) from the package's \code{extdata} directory and returns them as a
#'   named list of CytoCrunch objects. This is the recommended way to access the
#'   bundled demo data for exploring CytoCrunch's analytical pipeline.
#' @return A named list with four CytoCrunch objects:
#'   \describe{
#'     \item{blood}{3,000 cells from peripheral blood}
#'     \item{lymphNode}{3,000 cells from lymph node}
#'     \item{liver}{3,000 cells from liver}
#'     \item{spleen}{3,000 cells from spleen}
#'   }
#' @examples
#' demo      <- loadDemoData()
#' blood     <- demo$blood
#' lymphNode <- demo$lymphNode
#' liver     <- demo$liver
#' spleen    <- demo$spleen
#' @export
loadDemoData <- function() {
  blood <- new("CytoCrunch",
               sampleName       = "Blood3k",
               inputCSVFilePath = system.file("extdata", "Blood3k.ExtNode.csv",
                                              package = "CytoCrunch"))

  lymphNode <- new("CytoCrunch",
                   sampleName       = "LymphNode3k",
                   inputCSVFilePath = system.file("extdata", "LymphNode3k.ExtNode.csv",
                                                  package = "CytoCrunch"))

  liver <- new("CytoCrunch",
               sampleName       = "Liver3k",
               inputCSVFilePath = system.file("extdata", "Liver3k.ExtNode.csv",
                                              package = "CytoCrunch"))

  spleen <- new("CytoCrunch",
                sampleName       = "Spleen3k",
                inputCSVFilePath = system.file("extdata", "Spleen3k.ExtNode.csv",
                                               package = "CytoCrunch"))

  list(blood = blood, lymphNode = lymphNode, liver = liver, spleen = spleen)
}


#######################################################################
##         BASIC SLOT QUERIES     ##
#######################################################################
#' @title View the sample name
#' @description This function returns the sample name from the CytoCrunch object.
#' @return Returns the sampleName
#' @param object A CytoCrunch object
#' @rdname getSampleName
#' @examples
#' path <- system.file("extdata", "Blood3k.ExtNode.csv", package = "CytoCrunch")
#' blood <- new("CytoCrunch", sampleName = "Blood3k", inputCSVFilePath = path)
#' getSampleName(blood)
#' @docType methods
#' @export
setGeneric("getSampleName", function(object) {
  standardGeneric("getSampleName")
})
#' @rdname getSampleName
setMethod("getSampleName",
          "CytoCrunch",
          function(object){
            samName <- object@sampleName
            return(samName)
          }
)
#'
#' @title View parameter names
#' @description This function returns the parameter names if present from the exported population
#' @return Returns the parameter names from the exported population
#' @param object A CytoCrunch object
#' @rdname getParNames
#' @examples
#' path <- system.file("extdata", "Blood3k.ExtNode.csv", package = "CytoCrunch")
#' blood <- new("CytoCrunch", sampleName = "Blood3k", inputCSVFilePath = path)
#' getParNames(blood)
#' @docType methods
#' @export
setGeneric("getParNames", function(object) {
  standardGeneric("getParNames")
})
#' @rdname getParNames
setMethod("getParNames",
          "CytoCrunch",
          function(object){
            if(is.null(object@parameterNames$fjParNames)) {
              message("Parameter Names: None detected")
              return(NULL)
            } else {
              parNames <- object@parameterNames$fjParNames
              return(parNames)
            }
          })
#' @title View stain names
#' @description This function returns the stain names if present from the exported population
#' @return Returns the stain names if present from the exported population
#' @param object A CytoCrunch object
#' @rdname getStainNames
#' @examples
#' path <- system.file("extdata", "Blood3k.ExtNode.csv", package = "CytoCrunch")
#' blood <- new("CytoCrunch", sampleName = "Blood3k", inputCSVFilePath = path)
#' getStainNames(blood)
#' @docType methods
#' @export
setGeneric("getStainNames", function(object) {
  standardGeneric("getStainNames")
})
#' @rdname getStainNames
setMethod("getStainNames",
          "CytoCrunch",
          function(object){
            if(is.null(object@parameterNames$fjStainNames)) {
              message("Stain Names: None detected")
              return(NULL)
            } else {
              stNames <- object@parameterNames$fjStainNames
              return(stNames)
            }
})
