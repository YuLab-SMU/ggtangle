#' Compute a network layout
#'
#' A single entry point for the layouts supported by [ggplot.igraph()].
#' `layout` may be a layout function, the name of an igraph layout
#' (`"nicely"`, `"with_fr"`, ...), or one of the ggtangle layouts
#' (`"circular"`, `"linear"`, `"fishbone"`, ...). A layout that returns a
#' list with a `layout` component (as some igraph layouts do) is handled.
#'
#' @param graph an igraph object.
#' @param layout a layout function or a layout name.
#' @param ... additional arguments passed to the layout function.
#' @return a two-column matrix of node coordinates, in vertex order.
#' @export
#' @examples
#' g <- igraph::make_ring(5)
#' graph_layout(g, "circular")
graph_layout <- function(graph, layout = "nicely", ...) {
    if (!inherits(graph, "igraph")) {
        stop("`graph` must be an igraph object.", call. = FALSE)
    }
    fun <- get_igraph_layout(layout)
    ## Several igraph layouts (notably layout_nicely()) reuse stored `x`/`y`
    ## vertex attributes. A layout requested by name must compute fresh
    ## coordinates; use layout_xy() when the stored coordinates are wanted.
    if (is.character(layout) && all(c("x", "y") %in% igraph::vertex_attr_names(graph))) {
        graph <- igraph::delete_vertex_attr(graph, "x")
        graph <- igraph::delete_vertex_attr(graph, "y")
    }
    out <- fun(graph, ...)
    if (is.list(out)) {
        out <- out$layout
    }
    if (is.null(dim(out)) || ncol(out) < 2) {
        stop("the layout function must return a matrix with at least two columns.",
             call. = FALSE)
    }
    out <- as.matrix(out)[, 1:2, drop = FALSE]
    if (nrow(out) != igraph::vcount(graph)) {
        stop("the layout must return one coordinate per vertex.", call. = FALSE)
    }
    colnames(out) <- c("x", "y")
    out
}

#' Use vertex coordinates as the network layout
#'
#' Read the `x` and `y` vertex attributes and use them as the layout. This is
#' the layout to pass to [ggplot.igraph()] when coordinates were computed
#' beforehand, for example by a timeline layout or by another package.
#'
#' @param graph an igraph object carrying `x` and `y` vertex attributes.
#' @param x,y names of the vertex attributes that store the coordinates.
#' @return a two-column matrix of node coordinates, in vertex order.
#' @export
#' @examples
#' g <- igraph::make_ring(4)
#' igraph::V(g)$x <- 1:4
#' igraph::V(g)$y <- c(0, 1, 1, 0)
#' ggplot(g, layout = layout_xy) + geom_edge() + geom_point()
layout_xy <- function(graph, x = "x", y = "y") {
    if (!inherits(graph, "igraph")) {
        stop("`graph` must be an igraph object.", call. = FALSE)
    }
    xv <- igraph::vertex_attr(graph, x)
    yv <- igraph::vertex_attr(graph, y)
    if (is.null(xv) || is.null(yv)) {
        stop(sprintf("vertex attributes `%s` and `%s` are required by layout_xy().",
                     x, y), call. = FALSE)
    }
    out <- cbind(x = as.numeric(xv), y = as.numeric(yv))
    if (anyNA(out)) {
        stop("`layout_xy()` found missing vertex coordinates.", call. = FALSE)
    }
    out
}

#' @importFrom rlang caller_env
#' @importFrom yulab.utils yulab_abort
as_igraphlayout <- function(type, call = caller_env()) {
    if (type %in% igraph_layouts) {
        layout <- type
    } else {
        new_type <- sprintf("%s_%s", c("as", "in", "with", "on"), type)
        i <- which(new_type %in% igraph_layouts)
        if (length(i) == 0) {
            yulab_abort("Cannot find the igraph layout {.val {type}}", call = call)
        }
        layout <- new_type[i]
    }

    sprintf("layout_%s", layout)
}

is_igraphlayout <- function(type) {
    if (!is.character(type) || length(type) != 1L || is.na(type)) {
        return(FALSE)
    }
    if (type %in% igraph_layouts) {
        return(TRUE)
    } else {
        new_type <- sprintf("%s_%s", c("as", "in", "with", "on"), type)
        if (any(new_type %in% igraph_layouts)) {
            return(TRUE)
        }
    }

    return(FALSE)
}

#' @importFrom yulab.utils get_fun_from_pkg
get_igraph_layout <- function(layout) {
    if (is.function(layout)) {
        return(layout)
    }
    if ((is.matrix(layout) || is.data.frame(layout)) && ncol(layout) >= 2L) {
        mat <- as.matrix(layout)[, 1:2, drop = FALSE]
        storage.mode(mat) <- "double"
        return(function(graph, ...) mat)
    }
    if (!is.character(layout) || length(layout) != 1L || is.na(layout)) {
        stop("`layout` must be a layout function, a 2-column coordinate matrix/data.frame, or a single layout name.",
             call. = FALSE)
    }
    if (is_igraphlayout(layout)) {
        layout <- as_igraphlayout(layout)
    }

    if (layout == "layout_circular") {
        return(layout_circular)
    }

    if (layout == "layout_linear") {
        return(layout_linear)
    }

    if (layout == "layout_fishbone") {
        return(layout_fishbone)
    }

    if (layout == "layout_cnet_category_rail") {
        return(layout_cnet_category_rail)
    }

    get_fun_from_pkg("igraph", layout)
}

#' Circular layout
#'
#' @param graph A graph object.
#' @param sort.by The attribute to sort the nodes by. Default is NULL.
#' @param ... Additional arguments passed to \code{igraph::layout_in_circle}.
#' @return A matrix of coordinates.
#' @importFrom igraph layout_in_circle
#' @importFrom igraph V
#' @importFrom igraph degree
#' @export
#' @author Guangchuang Yu
layout_circular <- function(graph, sort.by = NULL, ...) {
    if (is.null(sort.by)) {
        return(layout_in_circle(graph, ...))
    }

    if (sort.by == "degree") {
        v <- degree(graph)
    } else {
        v <- vertex_attr(graph, sort.by)
    }

    if (is.null(v)) {
        warning("sort.by attribute not found, using default order")
        return(layout_in_circle(graph, ...))
    }

    ord <- order(v, decreasing = TRUE)
    layout_in_circle(graph, order = ord, ...)
}

#' Linear layout
#'
#' @param graph A graph object.
#' @param sort.by The attribute to sort the nodes by. Default is NULL.
#' @param ... Additional arguments.
#' @return A matrix of coordinates.
#' @export
#' @author Guangchuang Yu
layout_linear <- function(graph, sort.by = NULL, ...) {
    N <- length(V(graph))
    if (N == 0L) {
        return(matrix(numeric(0), nrow = 0L, ncol = 2L))
    }
    if (is.null(sort.by)) {
        return(matrix(c(as.numeric(seq_len(N)), rep(0, N)), ncol = 2L))
    }

    if (sort.by == "degree") {
        v <- degree(graph)
    } else {
        v <- vertex_attr(graph, sort.by)
    }

    if (is.null(v)) {
        warning("sort.by attribute not found, using default order")
        return(matrix(c(as.numeric(seq_len(N)), rep(0, N)), ncol = 2L))
    }

    ord <- order(v, decreasing = TRUE)
    x <- numeric(length(ord))
    x[ord] <- seq_along(ord)

    matrix(c(x, rep(0, length(x))), ncol = 2L)
}


igraph_layouts <- c(
    "as_bipartite",
    "as_star",
    "as_tree",
    "circular",
    "fishbone",
    "in_circle",
    "linear",
    "nicely",
    "on_grid",
    "on_sphere",
    "randomly",
    "with_dh",
    "with_drl",
    "with_gem",
    "with_graphopt",
    "with_fr",
    "with_kk",
    "with_lgl",
    "with_mds",
    "with_sugiyama"
)
