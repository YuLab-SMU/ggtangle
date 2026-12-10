#' Extract the igraph object behind a ggtangle network plot
#'
#' `get_graph()` returns the graph that a ggtangle network plot is drawing,
#' with the final layout stored as `x`/`y` vertex attributes. Nodes are matched
#' by the `name` vertex attribute: the `label` column and row order of
#' `p$data` are never used as node identity.
#'
#' @param p A network plot created by [ggplot()] on an `igraph` object, for
#'   example the output of [cnetplot()] or a `ggplot()` call in
#'   `enrichplot::emapplot()`.
#' @return An `igraph` object. The `x`/`y` vertex attributes hold the layout
#'   as drawn (including coordinates changed interactively). Columns of
#'   `p$data` that are not vertex attributes yet (for example columns added
#'   by `%<+%`) are attached as vertex attributes. The `name` attribute is
#'   never modified.
#' @importFrom igraph V "V<-" set_vertex_attr vertex_attr_names
#' @export
#' @examples
#' library(igraph)
#' g <- make_ring(5)
#' V(g)$name <- letters[1:5]
#' p <- ggplot(g, layout = layout_with_kk)
#' igraph::vcount(get_graph(p))
get_graph <- function(p) {
    if (!inherits(p, "ggtangle")) {
        stop("`p` must be a network plot created by ggtangle::ggplot().",
             call. = FALSE)
    }
    if (!exists("graph", envir = p$plot_env, inherits = FALSE)) {
        stop("The plot does not contain a graph object.", call. = FALSE)
    }

    g <- get("graph", envir = p$plot_env, inherits = FALSE)
    if (!inherits(g, "igraph")) {
        stop("The graph stored in the plot is not an igraph object.",
             call. = FALSE)
    }

    ## Check the graph first: ggplot.igraph() only copies `name` into the
    ## plot data when the graph actually has that attribute.
    vnames <- V(g)$name
    if (is.null(vnames) || length(vnames) != length(V(g))) {
        stop("The graph must have a `name` vertex attribute for every node.",
             call. = FALSE)
    }
    if (anyNA(vnames) || anyDuplicated(vnames)) {
        stop("The graph `name` vertex attribute must be unique and non-missing.",
             call. = FALSE)
    }

    d <- p$data
    if (is.null(d) || !all(c("x", "y", "name") %in% names(d))) {
        stop("The plot data must contain `x`, `y` and `name` columns; ",
             "`name` is required to identify nodes.", call. = FALSE)
    }
    if (anyNA(d$name) || anyDuplicated(d$name)) {
        stop("The plot data `name` column must be unique and non-missing.",
             call. = FALSE)
    }

    idx <- match(vnames, d$name)
    if (anyNA(idx)) {
        stop("The plot data is missing node(s): ",
             paste(unique(vnames[is.na(idx)]), collapse = ", "),
             call. = FALSE)
    }
    if (length(idx) != nrow(d)) {
        stop("The plot data has rows that are not nodes of the graph.",
             call. = FALSE)
    }

    ## `name` stays untouched; only the layout coordinates follow the plot.
    V(g)$x <- d$x[idx]
    V(g)$y <- d$y[idx]

    ## Carry over annotation columns (e.g. from `%<+%`) without overwriting
    ## attributes that already belong to the graph.
    reserved <- c("x", "y", "name", "label", ".ggtangle_id")
    present <- vertex_attr_names(g)
    for (col in setdiff(names(d), reserved)) {
        if (col %in% present) next
        g <- igraph::set_vertex_attr(g, col, value = d[[col]][idx])
    }

    g
}

#' Write a ggtangle network plot to a graph file
#'
#' @param p A network plot created by ggtangle.
#' @param file Output file path.
#' @param format Graph format, either `"graphml"` (for Cytoscape, Gephi, etc.)
#'   or `"dot"` (Graphviz).
#' @param ... Additional arguments passed to [igraph::write_graph()].
#' @details Export uses `igraph::write_graph()`. GraphML is the recommended
#'   format: it round-trips names and attributes. DOT keeps names and
#'   coordinates but is one-way — igraph cannot read DOT back. GML and Pajek
#'   are deliberately not offered: GML fails on some igraph builds (for
#'   example 2.3.4) and Pajek drops node names. For those formats call
#'   `igraph::write_graph(get_graph(p), ...)` directly.
#' @return The exported igraph object, invisibly.
#' @importFrom igraph edge_attr edge_attr_names set_edge_attr vertex_attr write_graph
#' @export
#' @examples
#' \dontrun{
#' library(igraph)
#' g <- make_ring(5)
#' V(g)$name <- letters[1:5]
#' p <- ggplot(g, layout = layout_with_kk)
#' write_network(p, tempfile(fileext = ".graphml"))
#' }
write_network <- function(
    p, file,
    format = c("graphml", "dot"),
    ...
) {
    format <- match.arg(format)
    g <- get_graph(p)

    ## igraph's GraphML writer rejects factor attributes. Annotations joined
    ## with `%<+%` are commonly factors, and some plots (e.g. the mnsea
    ## cnetplot) also attach factor edge attributes.
    for (attr in vertex_attr_names(g)) {
        if (is.factor(vertex_attr(g, attr))) {
            g <- igraph::set_vertex_attr(
                g, attr, value = as.character(vertex_attr(g, attr))
            )
        }
    }
    for (attr in edge_attr_names(g)) {
        if (is.factor(edge_attr(g, attr))) {
            g <- igraph::set_edge_attr(
                g, attr, value = as.character(edge_attr(g, attr))
            )
        }
    }

    igraph::write_graph(g, file, format = format, ...)
    invisible(g)
}
