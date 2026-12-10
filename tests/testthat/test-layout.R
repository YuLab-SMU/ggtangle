test_that("layout_xy reads the vertex coordinates", {
    g <- igraph::make_ring(4)
    igraph::V(g)$x <- c(1, 2, 3, 4)
    igraph::V(g)$y <- c(0, 1, 1, 0)
    out <- layout_xy(g)
    expect_equal(unname(out[, "x"]), c(1, 2, 3, 4))
    expect_equal(unname(out[, "y"]), c(0, 1, 1, 0))
})

test_that("layout_xy rejects graphs without coordinates", {
    g <- igraph::make_ring(3)
    expect_error(layout_xy(g), "required by layout_xy")
})

test_that("an explicit layout wins over stored coordinates", {
    g <- igraph::make_ring(3)
    igraph::V(g)$x <- c(10, 20, 30)
    igraph::V(g)$y <- c(0, 1, 0)

    stored <- ggplot(g, layout = layout_xy)
    expect_equal(stored$data$x, c(10, 20, 30))

    computed <- ggplot(g, layout = "circular")
    expect_false(identical(computed$data$x, c(10, 20, 30)))

    nicely <- ggplot(g, layout = "nicely")
    expect_false(identical(nicely$data$x, c(10, 20, 30)))
})

test_that("stored coordinates are used when layout is omitted", {
    g <- igraph::make_ring(3)
    igraph::V(g)$x <- c(10, 20, 30)
    igraph::V(g)$y <- c(0, 1, 0)
    p <- ggplot(g)
    expect_equal(p$data$x, c(10, 20, 30))
    expect_equal(p$data$y, c(0, 1, 0))
})

test_that("graph_layout returns a two-column matrix", {
    g <- igraph::make_ring(5)
    out <- graph_layout(g, "circular")
    expect_equal(dim(out), c(5, 2))
    expect_equal(colnames(out), c("x", "y"))
})

test_that("ggtangle layout names resolve", {
    g <- igraph::make_ring(5)
    out <- graph_layout(g, "linear")
    expect_equal(dim(out), c(5, 2))
})
