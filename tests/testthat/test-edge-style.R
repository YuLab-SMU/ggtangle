make_test_graph <- function() {
    g <- igraph::graph_from_data_frame(
        data.frame(from = c("a", "b"), to = c("c", "c")),
        vertices = data.frame(name = c("a", "b", "c"))
    )
    igraph::V(g)$x <- c(0, 0, 10)
    igraph::V(g)$y <- c(0, 10, 5)
    g
}

test_that("elbow edges expand to one four-point path per edge", {
    g <- make_test_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge(style = "elbow")
    )
    expect_equal(nrow(b$data[[1]]), 4 * igraph::ecount(g))
    expect_equal(length(unique(b$data[[1]]$group)), igraph::ecount(g))
})

test_that("elbow bend positions are staggered by default", {
    g <- make_test_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge(style = "elbow")
    )
    xmid <- b$data[[1]]$x
    ## each edge contributes two equal middle points, and the two edges use
    ## different middle positions
    expect_equal(length(unique(xmid)), 4)
})

test_that("curve style is built as a curved edge layer", {
    g <- make_test_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge(style = "curve")
    )
    expect_equal(nrow(b$data[[1]]), igraph::ecount(g))
})

test_that("trim = node stops at the ellipse boundary", {
    g <- make_test_graph()
    igraph::V(g)$rx <- 1
    igraph::V(g)$ry <- 1
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge(trim = "node")
    )
    e <- b$data[[1]]
    ## start of the first edge is one unit from (0, 0) toward (10, 5)
    expect_equal(e$x[1], 10 / sqrt(125), tolerance = 1e-8)
    expect_equal(e$y[1], 5 / sqrt(125), tolerance = 1e-8)
    ## end is one unit before (10, 5)
    expect_equal(e$xend[1], 10 - 10 / sqrt(125), tolerance = 1e-8)
    expect_equal(e$yend[1], 5 - 5 / sqrt(125), tolerance = 1e-8)
})

test_that("trim = node requires rx and ry", {
    g <- make_test_graph()
    expect_error(
        ggplot(g, layout = layout_xy) + geom_edge(trim = "node"),
        "requires `rx` and `ry`"
    )
})

test_that("interactive edge layers keep user aesthetics", {
    skip_if_not_installed("ggiraph")
    layer <- geom_edge_interactive(ggplot2::aes(tooltip = weight))
    expect_true(all(c("data_id", "tooltip") %in% names(layer$mapping)))

    text_layer <- geom_edge_text_interactive(ggplot2::aes(label = weight))
    expect_true(all(c("data_id", "label") %in% names(text_layer$mapping)))
})

test_that("vertical and horizontal elbow edges use two-point paths", {
    g <- igraph::graph_from_data_frame(
        data.frame(from = c("a", "b"), to = c("b", "c")),
        vertices = data.frame(name = c("a", "b", "c"))
    )
    igraph::V(g)$x <- c(0, 0, 1)
    igraph::V(g)$y <- c(1, 0, 0)

    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge(style = "elbow")
    )
    e <- b$data[[1]]
    vertical <- e[e$group == 1, , drop = FALSE]
    horizontal <- e[e$group == 2, , drop = FALSE]

    ## the vertical edge is a two-point path, ordered so the arrow points down
    expect_equal(nrow(vertical), 2)
    expect_lt(vertical$y[2], vertical$y[1])
    expect_equal(vertical$x[1], vertical$x[2])

    ## the horizontal edge is likewise a two-point path
    expect_equal(nrow(horizontal), 2)
    expect_equal(horizontal$y[1], horizontal$y[2])
    expect_gt(horizontal$x[2], horizontal$x[1])
})
