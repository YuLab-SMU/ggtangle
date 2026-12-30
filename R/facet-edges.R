## Facet-aware edge routing.
##
## `geom_edge()` is added to a plot before or after `facet_wrap()`, so the
## facet is not necessarily known when the layer is built. Layers therefore
## carry the node rows their endpoints refer to, and the panel assignment is
## resolved once the plot is built, when both the facet layout and the panel
## ids are available. Edges whose endpoints are not in the same panel are
## dropped; this keeps a flow that crosses panels from being drawn as a
## meaningless line in both of them.

.ggtangle_build_env <- new.env(parent = emptyenv())
.ggtangle_build_env$plot <- NULL

make_edge_data_fn <- function(edge_df) {
    force(edge_df)
    function(plot_data) {
        act_plot <- .ggtangle_build_env$plot
        if (is.null(act_plot)) {
            return(edge_df)
        }
        filter_edges_by_facet(edge_df, act_plot)
    }
}

#' @importFrom ggplot2 ggplot_build
#' @method ggplot_build ggtangle
#' @export
ggplot_build.ggtangle <- function(plot, ...) {
    prev <- .ggtangle_build_env$plot
    .ggtangle_build_env$plot <- plot
    on.exit(.ggtangle_build_env$plot <- prev, add = TRUE)
    NextMethod()
}
