library(ggtangle)

d <- data.frame(from = c("A", "A", "A", "B", "C", "F"),
                to   = c("B", "C", "D", "E", "F", "G"))

test_that('ggflow builds from from/to data', {
    p <- ggflow(d)
    expect_true(inherits(p, 'ggplot'))
})

test_that('ggflow accepts an igraph object', {
    g <- igraph::graph_from_data_frame(d)
    expect_true(inherits(ggflow(g), 'ggplot'))
})

test_that('ggflow passes arrow to geom_edge', {
    p <- ggflow(d, arrow = grid::arrow(type = 'closed'))
    b <- ggplot2::ggplot_build(p)
    expect_gt(length(b$data), 0)
})

test_that('ggflow shaves edge endpoints before drawing arrows', {
    edge <- data.frame(x = 0, y = 0, x2 = 10, y2 = 0)
    shaved <- ggtangle:::shave_edge_endpoints(edge, 0.2, 0.3)
    expect_equal(shaved$x, 2)
    expect_equal(shaved$x2, 7)

    p <- ggflow(d, start_shave = 0.2, end_shave = 0.3)
    expect_gt(nrow(ggplot2::ggplot_build(p)$data[[1]]), 0)
})
