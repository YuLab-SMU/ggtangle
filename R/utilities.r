

##' Convert a list of gene IDs to igraph object.
##'
##'
##' @title Convert gene IDs to igraph object
##' @param inputList A list of gene IDs.
##' @return A igraph object.
##' @importFrom igraph graph_from_data_frame
##' @author Guangchuang Yu
##' @noRd
list2graph <- function(inputList, directed = FALSE) {
    x <- list2df(inputList)
    g <- graph_from_data_frame(x, directed=directed)
    V(g)$.isCategory <- V(g)$name %in% names(inputList)
    size <- vapply(inputList, length, FUN.VALUE=numeric(1))
    # V(g)$size <- NA # ceiling(min(size)/2)
    # V(g)$size[1:length(size)] <- size
    V(g)$size <- igraph::degree(g)
    return(g)
}

graph2list <- function(graph) {
    e <- as_edgelist(graph)
    if (nrow(e) == 0L) return(list())
    split(e[, 2], e[, 1])
}

##' Convert a list of gene IDs to data.frame object.
##'
##'
##' @title Convert gene IDs to data.frame object
##' @param inputList A list of gene IDs
##' @return a data.frame object.
##' @noRd
list2df <- function(inputList) {
    if (length(inputList) == 0L) {
        return(data.frame(categoryID = character(0), Gene = character(0),
                          stringsAsFactors = FALSE))
    }
    lens <- lengths(inputList)
    nms <- names(inputList)
    if (is.null(nms)) {
        nms <- as.character(seq_along(inputList))
    }
    genes <- unlist(inputList, use.names = FALSE)
    if (is.null(genes)) genes <- character(0)
    data.frame(
        categoryID = rep.int(as.character(nms), lens),
        Gene = as.character(genes),
        stringsAsFactors = FALSE
    )
}

