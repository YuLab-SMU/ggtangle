

#' Plot an igraph object
#' 
#' @method ggplot igraph
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 aes
#' @importFrom stats setNames
#' @importFrom rlang .data
#' @importFrom igraph V
#' @importFrom igraph vertex_attr
#' @importFrom igraph vertex_attr_names
#' @importFrom ggfun theme_nothing
#' @param data an igraph object (or a mechgraph object for the
#'   `ggplot.mechgraph` method) to be converted and plotted.
#' @param mapping default aesthetics, default is `aes()`.
#' @param layout network layout. Supported values are the layout names
#'   handled by [graph_layout()] ([layout_circular()], [layout_linear()],
#'   [layout_fishbone()] and other ggtangle/igraph layouts), or a custom
#'   layout function. Default is `"nicely"`. When the graph already carries
#'   `x` and `y` vertex attributes and `layout` is omitted, those coordinates
#'   are used, so a layout computed beforehand is never silently replaced.
#' @param ... additional parameters passed to the layout function.
#' @param environment environment in which to evaluate the mapping, default is
#'   `parent.frame()`.
#' @export
ggplot.igraph <- function(data = NULL, 
        mapping = aes(), 
        layout = "nicely", 
        ..., 
        environment = parent.frame()
    ) {
    
    layout_missing <- missing(layout)
    if (layout_missing && all(c("x", "y") %in% vertex_attr_names(data))) {
        layout <- layout_xy
    }
    d <- as.data.frame(graph_layout(data, layout, ...))
    d$label <- V(data)$name
    if (is.null(d$label)) d$label <- as.character(V(data))
    d$.ggtangle_id <- as.character(seq_len(nrow(d)))
    
    # Copy vertex attributes into the plot data. `x` and `y` are reserved
    # for the layout: copying stored coordinates on top of an explicitly
    # requested layout would silently ignore the layout.
    vnames <- setdiff(vertex_attr_names(data), c("x", "y"))
    for (vattr in vnames) {
        d[[vattr]] <- vertex_attr(data, vattr)
    }

    p <- ggplot(d, aes(.data$x, .data$y)) + theme_nothing() 
    
    assign("graph", data, envir = p$plot_env) 
    
    class(p) <- c("ggtangle", class(p))
    return(p)
}

#' @rdname ggplot.igraph
#' @method ggplot mechgraph
#' @importFrom igraph as.igraph
#' @export
ggplot.mechgraph <- function(data = NULL, mapping = aes(), layout = "nicely",
                             ..., environment = parent.frame()) {
    g <- igraph::as.igraph(data)
    if (missing(layout)) {
        ggplot.igraph(g, mapping = mapping, ..., environment = environment)
    } else {
        ggplot.igraph(g, mapping = mapping, layout = layout, ...,
                      environment = environment)
    }
}

#' Layer to draw edges of a network
#'
#' Edges are drawn between the node coordinates stored in the plot data. The
#' default style is a straight segment. `style = "curve"` draws a quadratic
#' curve, and `style = "elbow"` draws an orthogonal two-segment path with a
#' shared horizontal (or vertical) run. Arrowheads are drawn at the end of the
#' edge, so `arrow` is passed through to the geometry.
#'
#' `trim = "node"` shortens both endpoints to the boundary of the node glyph.
#' It reads `rx` and `ry` vertex attributes (radii in data units) and is meant
#' for nodes drawn by a glyph layer such as `seqcombo::geom_virus()`. When the
#' plot is faceted, edges whose two endpoints are not in the same panel are
#' dropped, and the remaining edges are dispatched to the panel of their
#' endpoints.
#'
#' Supply `geom` to keep full control and restore the previous behaviour
#' (`geom_segment`, `ggfun::geom_bezier`, `ggiraph::geom_segment_interactive`,
#' ...); `style`, `trim` and `bend` are then ignored.
#'
#' @param mapping aesthetic mapping, default is NULL
#' @param data data to plot, default is NULL
#' @param style edge style, one of `"segment"`, `"curve"` or `"elbow"`.
#' @param geom geometric layer to draw lines. When supplied, it overrides
#'   `style` and the legacy behaviour is used.
#' @param trim whether to shorten endpoints. `"none"` keeps the endpoints,
#'   `"node"` trims them to the node glyph using `rx`/`ry` vertex attributes.
#' @param bend horizontal position of the elbow, between 0 and 1. A single
#'   value is staggered across edges so that their vertical runs do not
#'   overlap; a vector is used as is.
#' @param bend_spread amount of staggering applied to `bend`.
#' @param ... additional parameters passed to the geom, e.g. `arrow`,
#'   `curvature`, `start_shave`, `end_shave` and `type_shave`.
#' @return edge layer
#' @export
#' @examples 
#' flow_info <- data.frame(from = LETTERS[c(1,2,3,3,4,5,6)],
#'                         to = LETTERS[c(5,5,5,6,7,6,7)])
#' 
#' dd <- data.frame(
#'     label = LETTERS[1:7],
#'     v1 = abs(rnorm(7)),
#'     v2 = abs(rnorm(7)),
#'     v3 = abs(rnorm(7))
#' )
#' 
#' g = igraph::graph_from_data_frame(flow_info)
#' 
#' p <- ggplot(g)  + geom_edge()
#' library(ggplot2)
#' library(scatterpie)
#' 
#' p %<+% dd + 
#'     geom_scatterpie(cols = c("v1", "v2", "v3")) +
#'     geom_text(aes(label=label), nudge_y = .2) + 
#'     coord_fixed()
#'
geom_edge <- function(mapping = NULL, data = NULL,
                      style = c("segment", "curve", "elbow"),
                      geom = NULL,
                      trim = c("none", "node"),
                      bend = 0.5, bend_spread = 0.08, ...) {
    style <- match.arg(style)
    trim <- match.arg(trim)
    structure(
        list(
            mapping = mapping,
            data = data,
            style = style,
            trim = trim,
            geom = geom,
            params = list(bend = bend, bend_spread = bend_spread, ...)
        ),
        class = "layer_edge"
    )    
}

#' layer to draw edge labels of a network
#' 
#' @param mapping aesthetic mapping, default is NULL
#' @param data data to plot, default is NULL
#' @param geom geometric layer to draw text, default is geom_text
#' @param angle_calc how to calculate angle ('along' or 'none')
#' @param label_dodge dodge distance
#' @param ... additional parameter passed to 'geom'
#' @return text layer
#' @export
geom_edge_text <- function(mapping=NULL, data=NULL, geom = geom_text, angle_calc = "none", label_dodge = NULL, ...) {
    structure(
        list(
            mapping = mapping,
            data = data,
            geom = geom,
            params = list(angle_calc = angle_calc, label_dodge = label_dodge, ...)
        ),
        class = "layer_edge_text"
    )    
}


#' @importFrom igraph as_edgelist
#' @importFrom igraph edge_attr
#' @importFrom igraph edge_attr_names
#' @importFrom igraph V
get_edge_data <- function(g, names = FALSE) {
    # Use names=FALSE to get integer indices, avoiding ambiguity with non-unique labels
    e <- as.data.frame(as_edgelist(g, names = names))
    enames <- edge_attr_names(g)
    if(length(enames) > 0) {
        for (eattr in enames) {
            e[[eattr]] <- edge_attr(g, eattr)
        }
    }

    return(e)    
}

# Helper to prepare edge data with coordinates
get_edge_plot_data <- function(object, plot) {
    if (is.null(object$data)) {
        if (exists("graph", envir = plot$plot_env)) {
            g <- get("graph", envir = plot$plot_env)
            e <- get_edge_data(g)
        } else {
            stop("Graph object not found. Ensure plot was created with ggplot(graph_object).")
        }
    } else {
        e <- object$data
    }
    
    d <- plot$data
    
    # Check if edge list uses names (character/factor) or indices (numeric)
    if (is.character(e[,1]) || is.factor(e[,1])) {
        if (is.null(d$label)) {
            stop("Layout data missing 'label' column, cannot match named edges.")
        }
        idx1 <- match(as.character(e[,1]), as.character(d$label))
        idx2 <- match(as.character(e[,2]), as.character(d$label))
        
        if (any(is.na(idx1)) | any(is.na(idx2))) {
            stop("Some edge names not found in layout labels.")
        }
    } else {
        # Match based on indices
        # e[,1] and e[,2] are 1-based indices from as_edgelist(g, names=FALSE)
        idx1 <- e[,1]
        idx2 <- e[,2]
        
        # Check if indices are valid
        if (max(idx1, idx2) > nrow(d)) {
             stop("Edge indices exceed node data rows. Mismatch between graph and layout data.")
        }
    }
    
    d1 <- d[idx1, c("x", "y"), drop = FALSE]
    d2 <- d[idx2, c("x", "y"), drop = FALSE]
    
    names(d2) <- c("x2", "y2")
    dd <- cbind(d1, d2)
    edge_data <- cbind(e, dd)
    ## Endpoint indices are kept so that node-aware trimming and facet
    ## filtering can look up node attributes and panel membership.
    edge_data$.from_idx <- as.integer(idx1)
    edge_data$.to_idx <- as.integer(idx2)
    if (.check_interactive_attr(object)){
        edge_data$`.edge_id` <- paste0(e[,1], "_", e[,2]) 
    }
    return(edge_data)
}

#' Construct ggraph-compatible cubic Bezier control points for circular edges
#'
#' The old ggraph `geom_edge_arc()` uses two control points on the radial
#' segments from each endpoint toward the layout centre. This is the circular
#' branch of ggraph's `create_arc()` and is intentionally kept here so the
#' ggtangle backend can reproduce that geometry without depending on ggraph.
#'
#' @noRd
circular_bezier_edges <- function(edge_data) {
    if (is.null(edge_data) || nrow(edge_data) == 0) return(edge_data)
    cx <- mean(c(edge_data$x, edge_data$x2))
    cy <- mean(c(edge_data$y, edge_data$y2))
    x0 <- edge_data$x - cx
    y0 <- edge_data$y - cy
    x1 <- edge_data$x2 - cx
    y1 <- edge_data$y2 - cy
    dx <- x1 - x0
    dy <- y1 - y0
    half_dist <- sqrt(dx^2 + dy^2) / 2
    r0 <- sqrt(x0^2 + y0^2)
    r1 <- sqrt(x1^2 + y1^2)
    f0 <- ifelse(r0 > 0, 1 - half_dist / r0, 1)
    f1 <- ifelse(r1 > 0, 1 - half_dist / r1, 1)
    out <- data.frame(
        x = c(edge_data$x, cx + x0 * f0, cx + x1 * f1, edge_data$x2),
        y = c(edge_data$y, cy + y0 * f0, cy + y1 * f1, edge_data$y2),
        group = rep(seq_len(nrow(edge_data)), 4)
    )
    out <- out[order(out$group, rep(1:4, each = nrow(edge_data))), , drop = FALSE]
    extras <- edge_data[rep(seq_len(nrow(edge_data)), each = 4),
        setdiff(names(edge_data), c("x", "y", "x2", "y2")), drop = FALSE]
    cbind(out, extras)
}

#' Reverse edge endpoints so a single curvature value bows every edge outward
#'
#' `geom_curve()` draws all edges of a layer with one signed curvature, which
#' makes a radial layout look like a uniform pinwheel. For an edge with
#' direction `d = (dx, dy)` and outward vector `out = midpoint - centroid`,
#' positive curvature bulges toward the clockwise-perpendicular of `d`,
#' i.e. `(dy, -dx)`. Flipping the endpoints negates `d`, hence the bulge side,
#' so edges with `(dy, -dx) %*% out < 0` are reversed to bulge outward.
#'
#' @param edge_data data.frame with columns `x`, `y`, `x2`, `y2`
#' @return data.frame with some rows' endpoints swapped
#' @noRd
orient_edge_curvature <- function(edge_data) {
    if (is.null(edge_data) || nrow(edge_data) == 0) return(edge_data)
    cx <- mean(c(edge_data$x, edge_data$x2))
    cy <- mean(c(edge_data$y, edge_data$y2))
    dx <- edge_data$x2 - edge_data$x
    dy <- edge_data$y2 - edge_data$y
    out_x <- (edge_data$x + edge_data$x2) / 2 - cx
    out_y <- (edge_data$y + edge_data$y2) / 2 - cy
    dot <- dy * out_x - dx * out_y
    flip <- dot < 0 & (dx^2 + dy^2 > 0)
    flip[is.na(flip)] <- FALSE
    if (any(flip)) {
        tmp_x <- edge_data$x[flip]
        tmp_y <- edge_data$y[flip]
        edge_data$x[flip] <- edge_data$x2[flip]
        edge_data$y[flip] <- edge_data$y2[flip]
        edge_data$x2[flip] <- tmp_x
        edge_data$y2[flip] <- tmp_y
    }
    edge_data
}

# Shorten edge endpoints so arrows stop before node symbols.
shave_edge_endpoints <- function(edge_data, start_shave = 0, end_shave = 0,
                                 type_shave = c("proportion", "distance")) {
    type_shave <- match.arg(type_shave)
    if (is.null(edge_data) || nrow(edge_data) == 0) return(edge_data)
    start_shave <- rep_len(start_shave, nrow(edge_data))
    end_shave <- rep_len(end_shave, nrow(edge_data))
    dx <- edge_data$x2 - edge_data$x
    dy <- edge_data$y2 - edge_data$y
    if (type_shave == "proportion") {
        start_fraction <- start_shave
        end_fraction <- end_shave
    } else {
        len <- sqrt(dx^2 + dy^2)
        start_fraction <- ifelse(len > 0, start_shave / len, 0)
        end_fraction <- ifelse(len > 0, end_shave / len, 0)
    }
    edge_data$x <- edge_data$x + dx * start_fraction
    edge_data$y <- edge_data$y + dy * start_fraction
    edge_data$x2 <- edge_data$x2 - dx * end_fraction
    edge_data$y2 <- edge_data$y2 - dy * end_fraction
    edge_data
}

## Names of the variables used by the plot facet, when they can be recovered
## from the facet object. Expressions that cannot be matched to a data column
## are ignored so that the layer falls back to the previous behaviour.
facet_edge_vars <- function(plot) {
    f <- plot$facet
    vars <- character()
    if (inherits(f, "FacetWrap")) {
        vars <- names(f$params$facets)
    } else if (inherits(f, "FacetGrid")) {
        vars <- c(names(f$params$rows), names(f$params$cols))
    }
    vars <- vars[!is.na(vars) & nzchar(vars)]
    vars
}

## Drop edges whose endpoints are not in the same facet panel, and dispatch
## the remaining ones to the panel of their endpoints. Only edges that are
## entirely inside one panel are drawn; a flow that crosses panels has no
## meaningful line inside either one.
filter_edges_by_facet <- function(edge_data, plot) {
    if (is.null(edge_data) || nrow(edge_data) == 0L) return(edge_data)
    vars <- facet_edge_vars(plot)
    if (length(vars) == 0L) return(edge_data)
    d <- plot$data
    if (is.null(d) || is.null(edge_data$.from_idx)) return(edge_data)

    missing <- setdiff(vars, names(d))
    if (length(missing) > 0L) {
        warning(sprintf(
            "facet variable(s) %s not found in the node data; edges are drawn in every panel.",
            paste(sQuote(missing), collapse = ", ")
        ), call. = FALSE)
        return(edge_data)
    }

    i1 <- edge_data$.from_idx
    i2 <- edge_data$.to_idx
    keep <- rep(TRUE, nrow(edge_data))
    for (v in vars) {
        a <- d[[v]][i1]
        b <- d[[v]][i2]
        same <- as.character(a) == as.character(b)
        same[is.na(same)] <- is.na(a)[is.na(same)] & is.na(b)[is.na(same)]
        keep <- keep & same
    }

    edge_data <- edge_data[keep, , drop = FALSE]
    for (v in vars) {
        edge_data[[v]] <- d[[v]][i1[keep]]
    }
    edge_data
}

## Trim both endpoints to the boundary of an elliptical node glyph. The
## radii are read from `rx`/`ry` columns (data units), which glyph layers set
## as vertex attributes before plotting.
trim_edge_to_nodes <- function(edge_data, plot_data, rx = "rx", ry = "ry") {
    if (is.null(edge_data) || nrow(edge_data) == 0L) return(edge_data)
    if (!all(c(rx, ry) %in% names(plot_data))) {
        stop("`trim = \"node\"` requires `rx` and `ry` columns in the node data.",
             call. = FALSE)
    }
    i1 <- edge_data$.from_idx
    i2 <- edge_data$.to_idx
    if (is.null(i1) || is.null(i2)) {
        stop("`trim = \"node\"` requires edges that come from a graph layout.",
             call. = FALSE)
    }

    dx <- edge_data$x2 - edge_data$x
    dy <- edge_data$y2 - edge_data$y
    ## Fraction of the full vector at which the ray from the node centre
    ## reaches the ellipse: (t*dx/rx)^2 + (t*dy/ry)^2 = 1.
    fraction <- function(rx, ry) {
        denom <- sqrt((dx / rx)^2 + (dy / ry)^2)
        f <- ifelse(is.finite(denom) & denom > 0, 1 / denom, 0)
        f[!is.finite(f)] <- 0
        pmin(pmax(f, 0), 0.5)
    }

    f1 <- fraction(plot_data[[rx]][i1], plot_data[[ry]][i1])
    f2 <- fraction(plot_data[[rx]][i2], plot_data[[ry]][i2])
    edge_data$x <- edge_data$x + dx * f1
    edge_data$y <- edge_data$y + dy * f1
    edge_data$x2 <- edge_data$x2 - dx * f2
    edge_data$y2 <- edge_data$y2 - dy * f2
    edge_data
}

## Expand each edge into a four-point orthogonal path: out, across, in.
elbow_edge_data <- function(edge_data, bend = 0.5, bend_spread = 0.08) {
    n <- nrow(edge_data)
    if (n == 0L) return(edge_data)
    if (length(bend) == 1L && n > 1L) {
        bend <- bend + bend_spread * seq(-(n - 1) / 2, (n - 1) / 2, length.out = n)
    }
    bend <- rep_len(bend, n)
    bend <- pmin(pmax(bend, .Machine$double.eps), 1 - .Machine$double.eps)
    xmid <- edge_data$x + (edge_data$x2 - edge_data$x) * bend

    x <- edge_data$x
    y <- edge_data$y
    x2 <- edge_data$x2
    y2 <- edge_data$y2
    ## A vertical or horizontal edge has no meaningful elbow. More
    ## importantly, its four-point path would end in a zero-length segment and
    ## the arrowhead would have no direction to follow. Draw those edges as a
    ## two-point path so the arrow always points at the target node.
    tol <- 1e-8
    straight <- abs(x2 - x) < tol | abs(y2 - y) < tol

    rows <- lapply(seq_len(n), function(i) {
        d <- if (straight[i]) {
            edge_data[rep(i, 2L), , drop = FALSE]
        } else {
            edge_data[rep(i, 4L), , drop = FALSE]
        }
        if (straight[i]) {
            d$x <- c(x[i], x2[i])
            d$y <- c(y[i], y2[i])
        } else {
            d$x <- c(x[i], xmid[i], xmid[i], x2[i])
            d$y <- c(y[i], y[i], y2[i], y2[i])
        }
        d$.edge_id <- i
        d
    })
    do.call(rbind, rows)
}

edge_mapping <- function(object_mapping, default_mapping,
                         drop = character()) {
    if (is.null(object_mapping)) return(default_mapping)
    extra <- object_mapping[setdiff(names(object_mapping), names(default_mapping))]
    if (length(drop) > 0L) {
        extra <- extra[setdiff(names(extra), drop)]
    }
    utils::modifyList(default_mapping, extra)
}

#' @importFrom ggplot2 ggplot_add geom_path geom_curve
#' @importFrom utils modifyList
#' @method ggplot_add layer_edge
#' @export 
ggplot_add.layer_edge <- function(object, plot, object_name, ...) {
    params <- object$params
    edge_data <- get_edge_plot_data(object, plot)
    edge_data <- filter_edges_by_facet(edge_data, plot)

    if (identical(object$trim, "node")) {
        edge_data <- trim_edge_to_nodes(edge_data, plot$data)
    }

    start_shave <- if (is.null(params$start_shave)) 0 else params$start_shave
    end_shave <- if (is.null(params$end_shave)) 0 else params$end_shave
    type_shave <- if (is.null(params$type_shave)) "proportion" else params$type_shave
    edge_data <- shave_edge_endpoints(edge_data, start_shave, end_shave, type_shave)
    if (nrow(edge_data) == 0L) return(plot)
    edge_data$.edge_id <- seq_len(nrow(edge_data))
    params$data <- edge_data

    special_params <- c("angle_calc", "label_dodge", "start_shave",
                        "end_shave", "type_shave", "bend", "bend_spread")

    ## A custom geom keeps the legacy behaviour (segment, bezier, interactive).
    if (!is.null(object$geom)) {
        default_mapping <- aes(
            x = .data$x, y = .data$y,
            xend = .data$x2, yend = .data$y2,
            group = .data$.edge_id
        )
        params$mapping <- edge_mapping(object$mapping, default_mapping)

        if (identical(object$geom, ggfun::geom_bezier) ||
            identical(object$geom, ggfun::GeomBezier)) {
            params$data <- circular_bezier_edges(edge_data)
            params$mapping <- aes(x = .data$x, y = .data$y, group = .data$group)
            params$curvature <- NULL
        } else if (!is.null(params$curvature)) {
            len2 <- (edge_data$x2 - edge_data$x)^2 + (edge_data$y2 - edge_data$y)^2
            params$data <- edge_data[is.na(len2) | len2 > 0, , drop = FALSE]
            params$data <- orient_edge_curvature(params$data)
        }

        geom_params <- params[!names(params) %in% special_params]
        layer <- do.call(object$geom, geom_params)
        return(ggplot_add(mark_edge_layer(layer, edge_data), plot, object_name, ...))
    }

    style <- object$style
    if (style == "segment" && !is.null(params$curvature)) {
        style <- "curve"
    }

    if (style == "elbow") {
        params$data <- elbow_edge_data(edge_data, params$bend, params$bend_spread)
        params$mapping <- edge_mapping(
            object$mapping,
            aes(x = .data$x, y = .data$y, group = .data$.edge_id),
            drop = c("x", "y", "xend", "yend", "group")
        )
        params$curvature <- NULL
        geom_params <- params[!names(params) %in% special_params]
        layer <- do.call(geom_path, geom_params)
    } else if (style == "curve") {
        params$mapping <- edge_mapping(
            object$mapping,
            aes(x = .data$x, y = .data$y, xend = .data$x2, yend = .data$y2,
                group = .data$.edge_id)
        )
        if (is.null(params$curvature)) params$curvature <- 0.2
        geom_params <- params[!names(params) %in% special_params]
        layer <- do.call(geom_curve, geom_params)
    } else {
        params$mapping <- edge_mapping(
            object$mapping,
            aes(x = .data$x, y = .data$y, xend = .data$x2, yend = .data$y2,
                group = .data$.edge_id)
        )
        geom_params <- params[!names(params) %in% special_params]
        layer <- do.call(geom_segment, geom_params)
    }

    ggplot_add(mark_edge_layer(layer, edge_data), plot, object_name, ...)
}

## Remember which layers are edge layers and which node rows their endpoints
## refer to. The facet is often added *after* the edge layer, so panel
## filtering happens in `ggplot_build.ggtangle()` rather than here.
mark_edge_layer <- function(layer, edge_data) {
    layer$ggtangle_edge <- TRUE
    layer$ggtangle_from_idx <- edge_data$.from_idx
    layer$ggtangle_to_idx <- edge_data$.to_idx
    layer
}

#' @method ggplot_add layer_edge_text
#' @export 
#' @importFrom rlang sym
ggplot_add.layer_edge_text <- function(object, plot, object_name, ...) {
    params <- object$params
    edge_data <- get_edge_plot_data(object, plot)
    edge_data <- filter_edges_by_facet(edge_data, plot)
    if (nrow(edge_data) == 0L) return(plot)
    edge_data$.edge_id <- seq_len(nrow(edge_data))
    
    # Calculate midpoints and angles
    lbl_data <- edge_data
    lbl_data$x_mid <- (lbl_data$x + lbl_data$x2) / 2
    lbl_data$y_mid <- (lbl_data$y + lbl_data$y2) / 2
    
    if (!is.null(params$angle_calc) && params$angle_calc == "along") {
        ang <- atan2(lbl_data$y2 - lbl_data$y, lbl_data$x2 - lbl_data$x) * 180 / pi
        # Normalize angle to [-90, 90] for readability
        lbl_data$angle <- ifelse(ang > 90, ang - 180, ifelse(ang < -90, ang + 180, ang))
    } else {
        lbl_data$angle <- 0
    }
    
    # Dodge (placeholder logic)
    # if (!is.null(params$label_dodge)) { ... }
    
    params$data <- lbl_data
    
    default_mapping <- aes(x = !!sym("x_mid"), y = !!sym("y_mid"),
                           group = .data$.edge_id)
    
    # Auto map angle if calculated
    if (!is.null(params$angle_calc) && params$angle_calc == "along") {
        # Check if user already mapped angle
        if (is.null(object$mapping) || !"angle" %in% names(object$mapping)) {
             default_mapping <- modifyList(default_mapping, aes(angle = !!sym("angle")))
        }
    }

    if (is.null(object$mapping)) {
        params$mapping <- default_mapping
    } else {
        params$mapping <- modifyList(default_mapping, object$mapping)
    }
    
    # Remove custom params before calling geom
    special_params <- c("angle_calc", "label_dodge", "start_shave", "end_shave", "type_shave")
    geom_params <- params[!names(params) %in% special_params]
    
    layer <- do.call(object$geom, geom_params)
    ggplot_add(mark_edge_layer(layer, edge_data), plot, object_name, ...)
}

.check_interactive_attr <- function(x){
    attrs <- c("tooltip", "data_id", "onclick")
    flag <- any(names(x$mapping) %in% attrs)
    return(flag)
}
