
#' Drag the nodes of a network to update the layout of the network
#'
#' @param p the network diagram created by ggtangle.
#' @param g an corresponding igraph object. Default is to extract the graph
#'   from the plot with [get_graph()].
#'
#' @importFrom igraph tk_coords
#' @importFrom igraph tkplot
#' @importFrom igraph V
#' @export
#' @return an updated ggtangle network plot. Assign the result to keep the
#'   new layout: `p <- drag_network(p)`.
#' @examples
#' \dontrun{
#' library(igraph)
#'
#' flow_info <- data.frame(from = c(1,2,3,3,4,5,6),
#'                         to = c(5,5,5,6,7,6,7))
#' g <- graph_from_data_frame(flow_info)
#' p <- ggplot(g, layout = layout_nicely) + geom_edge()
#' pp <- drag_network(p)
#' }
drag_network <- function(p, g = NULL) {
    if (is.null(g)) g = get_graph(p)
    if (!inherits(g, "igraph")) {
        stop("`g` must be an igraph object.", call. = FALSE)
    }

    ## The plot data may be in a different order than the graph vertices.
    ## Always write dragged coordinates back by node name.
    node_names <- V(g)$name
    if (is.null(node_names) || anyNA(node_names) || anyDuplicated(node_names)) {
        stop("`g` must have a unique `name` vertex attribute for every node.",
             call. = FALSE)
    }
    idx <- match(node_names, p$data$name)
    if (anyNA(idx) || length(idx) != nrow(p$data)) {
        stop("The plot data must contain exactly one row per node of `g`, ",
             "matched by `name`.", call. = FALSE)
    }

    nodeColor <- V(g)$color
    # If the color of the node is continuous, an error will be reported.
    # So assign the color to black.
    if (length(.tkplot.convert.color(nodeColor)) == 0) {
        V(g)$color <- "black"
    }

    x <- tkplot(g)
    # if use 'igraph:::.tkplot.get(x)', the plot will upside down.
    y <- tk_coords(x)
    while(TRUE) {
        y2 <- tryCatch(tk_coords(x), error=function(e) NULL)
        if (is.null(y2)) break
        if (identical(y, y2)) {
            Sys.sleep(1)
            next
        } else {
            y <- y2
            if (nrow(y) != length(idx)) {
                stop("`tkplot()` returned coordinates that do not match ",
                     "the graph nodes.", call. = FALSE)
            }
            p$data$x[idx] <- y[, 1]
            p$data$y[idx] <- y[, 2]
            print(p)
        }
    }
    invisible(p)
}


.tkplot.convert.color <- getFromNamespace(".tkplot.convert.color", "igraph")
