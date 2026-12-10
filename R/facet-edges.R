## Facet-aware edge routing.
##
## `geom_edge()` is added to a plot before or after `facet_wrap()`, so the
## facet is not necessarily known when the layer is built. Layers therefore
## carry the node rows their endpoints refer to, and the panel assignment is
## resolved once the plot is built, when both the facet layout and the panel
## ids are available. Edges whose endpoints are not in the same panel are
## dropped; this keeps a flow that crosses panels from being drawn as a
## meaningless line in both of them.

#' @importFrom ggplot2 ggplot_build
#' @method ggplot_build ggtangle
#' @export
ggplot_build.ggtangle <- function(plot, ...) {
    built <- NextMethod()
    filter_edge_layer_panels(built, plot)
}

filter_edge_layer_panels <- function(built, plot) {
    layers <- plot$layers
    if (is.null(layers) || length(layers) == 0L) return(built)
    if (is.null(built$data) || length(built$data) == 0L) return(built)

    n <- min(length(layers), length(built$data))
    for (i in seq_len(n)) {
        layer <- layers[[i]]
        if (is.null(layer) || !isTRUE(layer$ggtangle_edge)) next
        built$data[[i]] <- filter_edge_panel_rows(
            built$data[[i]], built$layout$layout, plot, layer
        )
    }
    built
}

filter_edge_panel_rows <- function(data, layout, plot, layer) {
    if (is.null(data) || nrow(data) == 0L) return(data)
    vars <- facet_edge_vars(plot)
    if (length(vars) == 0L) return(data)

    i1 <- layer$ggtangle_from_idx
    i2 <- layer$ggtangle_to_idx
    if (is.null(i1) || is.null(i2)) return(data)

    node <- plot$data
    if (is.null(node) || !all(vars %in% names(node)) ||
        !all(vars %in% names(layout))) {
        return(data)
    }

    id <- data$group
    if (is.null(id)) return(data)
    id <- as.integer(id)
    if (anyNA(id) || any(id < 1L) || any(id > length(i1))) return(data)

    f1 <- node[i1[id], vars, drop = FALSE]
    f2 <- node[i2[id], vars, drop = FALSE]
    key1 <- facet_key(f1, vars)
    key2 <- facet_key(f2, vars)
    panel_key <- facet_key(layout, vars)
    target <- layout$PANEL[match(key1, panel_key)]

    keep <- key1 == key2 &
        !is.na(target) &
        as.character(data$PANEL) == as.character(target)
    data[keep, , drop = FALSE]
}

facet_key <- function(data, vars) {
    if (length(vars) == 0L) return(rep("", nrow(data)))
    values <- lapply(vars, function(v) {
        x <- as.character(data[[v]])
        x[is.na(x)] <- "\u0001NA"
        x
    })
    do.call(paste, c(values, sep = "\r"))
}
