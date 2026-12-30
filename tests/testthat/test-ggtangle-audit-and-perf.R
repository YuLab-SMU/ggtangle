test_that("ggplot.igraph forwards mapping aesthetics and environment to layers", {
    g <- igraph::make_ring(4)
    igraph::V(g)$name <- letters[1:4]
    igraph::V(g)$module <- c("M1", "M1", "M2", "M2")
    scale_mult <- 2.5

    p <- ggplot(g, ggplot2::aes(color = module, size = seq_along(name) * scale_mult),
                layout = "circular") +
        ggplot2::geom_point()
    b <- ggplot2::ggplot_build(p)
    expect_equal(length(unique(b$data[[1]]$colour)), 2L)
    expect_gt(diff(range(b$data[[1]]$size)), 0)
})

test_that("cnetplot circular bezier arcs preserve color_edge = 'category' aesthetics", {
    sets <- list(
        Pathway_A = c("G1", "G2", "G3"),
        Pathway_B = c("G2", "G4", "G5"),
        Pathway_C = c("G5", "G6")
    )
    p <- cnetplot(sets, circular = TRUE, curvature = 0.2,
                  color_edge = "category", node_label = "none")
    b <- ggplot2::ggplot_build(p)
    ## Layer 1 is the bezier edge layer; distinct categories must yield distinct colours
    edge_cols <- unique(b$data[[1]]$colour)
    expect_equal(length(edge_cols), 3L)
})

test_that("faceted networks handle discrete edge aesthetics, expression facets, elbow paths, free scales, and non-mutation", {
    g <- igraph::graph_from_data_frame(
        data.frame(
            from = c("a1", "a2", "b1", "a1"),
            to   = c("a2", "a3", "b2", "b1"),
            etype = c("activation", "inhibition", "activation", "crosstalk"),
            stringsAsFactors = FALSE
        ),
        vertices = data.frame(
            name = c("a1", "a2", "a3", "b1", "b2"),
            x    = c(0,   1,    2,    100,  102),
            y    = c(0,   1,    0,    200,  201),
            grp  = c("G1", "G1", "G1", "G2", "G2"),
            stringsAsFactors = FALSE
        )
    )

    ## Base plot created before faceting, with discrete edge colour + elbow style
    p_base <- ggplot(g, layout = layout_xy) +
        geom_edge(ggplot2::aes(color = etype), style = "elbow") +
        geom_edge_text(ggplot2::aes(label = etype)) +
        ggplot2::geom_point()

    ## Expression facet reversing panel order + scales = "free"
    p_fac <- p_base + ggplot2::facet_wrap(~ factor(grp, levels = c("G2", "G1")),
                                          scales = "free")
    b <- ggplot2::ggplot_build(p_fac)

    ## Cross-panel edge a1 -> b1 must be dropped:
    ## G2 (PANEL 1) has 1 bent edge (4 rows), G1 (PANEL 2) has 2 bent edges (8 rows)
    edge_built <- b$data[[1]]
    expect_equal(nrow(edge_built[edge_built$PANEL == 1, , drop = FALSE]), 4L)
    expect_equal(nrow(edge_built[edge_built$PANEL == 2, , drop = FALSE]), 8L)

    ## Edge text layer (layer 2): 1 label in PANEL 1 (G2), 2 labels in PANEL 2 (G1)
    txt_built <- b$data[[2]]
    expect_equal(nrow(txt_built[txt_built$PANEL == 1, , drop = FALSE]), 1L)
    expect_equal(nrow(txt_built[txt_built$PANEL == 2, , drop = FALSE]), 2L)

    ## Free x-scales must NOT be polluted by the other panel's [0..2] vs [100..102] coordinates!
    xr1 <- b$layout$panel_params[[1]]$x.range
    xr2 <- b$layout$panel_params[[2]]$x.range
    expect_gt(xr1[1], 90)
    expect_lt(xr2[2], 10)

    ## Unfaceted base plot must remain completely unmutated after building p_fac
    b_base <- ggplot2::ggplot_build(p_base)
    expect_equal(nrow(b_base$data[[1]]), 16L)
})

test_that("0-edge graphs, self-loops under style='curve', and 0-vertex layouts run without warnings", {
    g_iso <- igraph::make_empty_graph(4, directed = FALSE)
    igraph::V(g_iso)$name <- paste0("N", 1:4)
    igraph::V(g_iso)$x <- 1:4
    igraph::V(g_iso)$y <- c(0, 1, 0, 1)

    warns <- character(0)
    b_iso <- withCallingHandlers(
        ggplot2::ggplot_build(ggplot(g_iso) + geom_edge() + ggplot2::geom_point()),
        warning = function(w) {
            warns <<- c(warns, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    expect_equal(warns, character(0))
    expect_equal(length(b_iso$data), 1L)
    expect_equal(nrow(b_iso$data[[1]]), 4L)

    ## Graph with a self-loop under style = "curve" must drop the zero-chord self-loop cleanly
    g_loop <- igraph::graph_from_data_frame(
        data.frame(from = c("A", "A"), to = c("A", "B")),
        vertices = data.frame(name = c("A", "B"), x = c(0, 5), y = c(0, 3))
    )
    warns_loop <- character(0)
    p_loop <- withCallingHandlers(
        ggplot(g_loop) + geom_edge(style = "curve") + ggplot2::geom_point(),
        warning = function(w) {
            warns_loop <<- c(warns_loop, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    b_loop <- withCallingHandlers(
        ggplot2::ggplot_build(p_loop),
        warning = function(w) {
            warns_loop <<- c(warns_loop, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    expect_equal(warns_loop, character(0))
    expect_equal(nrow(b_loop$data[[1]]), 1L)
    ## Ensure full grid rendering succeeds without curveGrob NaN failure
    gt <- ggplot2::ggplotGrob(p_loop)
    expect_s3_class(gt, "gtable")

    ## 0-vertex graph layouts return 0 x 2 matrices instead of c(1, 0)
    g0 <- igraph::make_empty_graph(0)
    expect_equal(dim(layout_linear(g0)), c(0L, 2L))
    expect_equal(dim(layout_fishbone(g0)), c(0L, 2L))
})

test_that("directed curved edges with arrowheads never reverse source -> target direction", {
    ## Clockwise edge B(0,1) -> A(1,0) has dot = dy*out_x - dx*out_y = -1 < 0,
    ## which orient_edge_curvature() flips when undirected, but MUST preserve when arrow is set.
    g <- igraph::graph_from_data_frame(
        data.frame(from = c("B", "D"), to = c("A", "C")),
        directed = TRUE,
        vertices = data.frame(
            name = c("A", "B", "C", "D"),
            x    = c(1,   0,  -1,   0),
            y    = c(0,   1,   0,  -1)
        )
    )
    p_dir <- ggplot(g) +
        geom_edge(geom = ggplot2::geom_curve, curvature = 0.25,
                  arrow = grid::arrow(type = "closed"))
    b_dir <- ggplot2::ggplot_build(p_dir)
    ed <- b_dir$data[[1]]
    ## Edge 1 must still start at B (0, 1) and end at A (1, 0) so arrowhead lands on A!
    expect_equal(ed$x[1], 0)
    expect_equal(ed$y[1], 1)
    expect_equal(ed$xend[1], 1)
    expect_equal(ed$yend[1], 0)
})

test_that("named edges match canonical node name even after display label relabeling and row reordering", {
    g <- igraph::graph_from_data_frame(
        data.frame(from = c("id1", "id2"), to = c("id2", "id3")),
        vertices = data.frame(name = c("id1", "id2", "id3"),
                              x = c(0, 10, 20), y = c(0, 5, 0))
    )
    p <- ggplot(g)
    ## Reorder p$data rows and overwrite display labels
    p$data <- p$data[c(3, 1, 2), , drop = FALSE]
    p$data$label <- c("Gene Gamma", "Gene Alpha", "Gene Beta")

    ## Both default graph edges (numeric indices) and named edge tables (using canonical ids) must align
    b1 <- ggplot2::ggplot_build(p + geom_edge())
    expect_equal(b1$data[[1]]$x, c(0, 10))
    expect_equal(b1$data[[1]]$xend, c(10, 20))

    ed_named <- data.frame(from = c("id1", "id2"), to = c("id2", "id3"), w = c(1, 2))
    b2 <- ggplot2::ggplot_build(p + geom_edge(data = ed_named))
    expect_equal(b2$data[[1]]$x, c(0, 10))
    expect_equal(b2$data[[1]]$xend, c(10, 20))
})

test_that("subset_cnet_list(showCategory = 0), list2df(), and standalone geom_cnet_label() behave cleanly", {
    sets <- list(A = c("g1", "g2"), B = c("g2", "g3"))
    expect_equal(length(ggtangle:::subset_cnet_list(sets, 0)), 0L)
    expect_error(cnetplot(sets, showCategory = 0), "No non-empty categories")

    df <- ggtangle:::list2df(sets)
    expect_equal(df$categoryID, c("A", "A", "B", "B"))
    expect_equal(df$Gene, c("g1", "g2", "g2", "g3"))
    expect_equal(nrow(ggtangle:::list2df(list())), 0L)

    ## Standalone ggplot(g) + geom_cnet_label() when `data` is not in plot_env
    make_standalone <- function() {
        g <- ggtangle:::list2graph(sets)
        ggplot(g) + geom_edge() + geom_cnet_label(node_label = "share")
    }
    p_lbl <- make_standalone()
    b_lbl <- ggplot2::ggplot_build(p_lbl)
    expect_equal(b_lbl$data[[2]]$label, "g2")

    ## Direct numeric coordinate matrix passed as `layout` to ggplot.igraph()
    g_ring <- igraph::make_ring(4)
    mat_xy <- cbind(c(0, 1, 1, 0), c(0, 0, 1, 1))
    p_mat <- ggplot(g_ring, layout = mat_xy) + geom_edge()
    expect_equal(unname(p_mat$data$x), mat_xy[, 1])
    expect_equal(unname(p_mat$data$y), mat_xy[, 2])

    ## Multi-node DAG layout_fishbone() with linkage edge labels (works on igraph 1.x & 2.x)
    fb_edges <- data.frame(
        from  = c("B1", "B2", "RootBranch"),
        to    = c("RootBranch", "RootBranch", "Sink"),
        label = c("a1-6", "a1-3", "b1-4")
    )
    g_fb <- igraph::graph_from_data_frame(fb_edges, directed = TRUE)
    coords_fb <- ggtangle:::layout_fishbone(g_fb)
    expect_equal(dim(coords_fb), c(4L, 2L))
    expect_false(anyNA(coords_fb))
})
