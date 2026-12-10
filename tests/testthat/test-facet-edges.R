make_facet_graph <- function() {
    g <- igraph::graph_from_data_frame(
        data.frame(from = c("a", "b", "c"), to = c("b", "c", "a")),
        vertices = data.frame(name = c("a", "b", "c"))
    )
    igraph::V(g)$x <- c(0, 0, 1)
    igraph::V(g)$y <- c(0, 1, 0.5)
    igraph::V(g)$grp <- c("P1", "P1", "P2")
    g
}

test_that("only edges inside one facet panel are drawn", {
    g <- make_facet_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge() + geom_point() +
            ggplot2::facet_wrap(~grp)
    )
    expect_equal(nrow(b$data[[1]]), 1)
    expect_equal(as.character(unique(b$data[[1]]$PANEL)), "1")
})

test_that("facet order does not change edge filtering", {
    g <- make_facet_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + ggplot2::facet_wrap(~grp) +
            geom_edge() + geom_point()
    )
    expect_equal(nrow(b$data[[1]]), 1)
    expect_equal(as.character(unique(b$data[[1]]$PANEL)), "1")
})

test_that("edge labels follow the same panel rule", {
    g <- make_facet_graph()
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge() +
            geom_edge_text(ggplot2::aes(label = V1)) +
            ggplot2::facet_wrap(~grp)
    )
    expect_equal(nrow(b$data[[2]]), 1)
})

test_that("edges crossing panels are dropped under facet_grid too", {
    g <- make_facet_graph()
    igraph::V(g)$row <- c("R1", "R1", "R2")
    b <- ggplot2::ggplot_build(
        ggplot(g, layout = layout_xy) + geom_edge() + geom_point() +
            ggplot2::facet_grid(~row)
    )
    expect_equal(nrow(b$data[[1]]), 1)
})
