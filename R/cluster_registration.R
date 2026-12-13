#' Register a parallel cluster for parallel processing.
#'
#' This function creates and registers a parallel cluster for parallel processing in R.
#' 
#' @param num_cores The number of CPU cores to be used in the parallel cluster.
#'
#' @return A parallel cluster object registered for parallel processing.
#' @export 
#' 
#' @examples
#' \dontrun{
#' # Example usage:
#' cluster <- register_cluster(4)
#' # Use the registered cluster for parallel processing
#' }
register_cluster <- function(num_cores) {
    cluster <- parallel::makeCluster(num_cores)
    doParallel::registerDoParallel(cluster)
    return(cluster)
}

#' Unregister a parallel cluster used for parallel processing
#'
#' Stops a previously registered parallel cluster (if provided) and resets the
#' \pkg{foreach} backend to sequential execution via
#' \code{foreach::registerDoSEQ()}. If the cluster cannot be stopped, a warning
#' is issued and the backend is still reset.
#'
#' @param cluster The parallel cluster object to stop and unregister (default is \code{NULL}).
#' @return Invisibly returns \code{NULL}.
#' @export
unregister_cluster <- function(cluster = NULL) {
    if (!is.null(cluster)) {
        tryCatch(
            parallel::stopCluster(cluster),
            error = function(e) {
                warning(
                    "The parallel cluster could not be stopped; worker processes ",
                    "may still be running. Reason: ", conditionMessage(e),
                    call. = FALSE
                )
            }
        )
    }
    foreach::registerDoSEQ()
    invisible(NULL)
}
