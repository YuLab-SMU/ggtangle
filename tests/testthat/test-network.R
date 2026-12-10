test_that("get_graph returns the plotted graph with layout coordinates", {
    g <- igraph::make_ring(5)
    igraph::V(g)$name <- letters[1:5]
    p <- ggplot(g, layout = igraph::layout_with_kk)

    out <- get_graph(p)
    expect_s3_class(out, "igraph")
    expect_equal(igraph::V(out)$name, letters[1:5])
    expect_equal(igraph::V(out)$x, p$data$x)
    expect_equal(igraph::V(out)$y, p$data$y)
})

test_that("get_graph matches nodes by name, not by row order", {
    g <- igraph::make_ring(5)
    igraph::V(g)$name <- letters[1:5]
    p <- ggplot(g, layout = igraph::layout_with_kk)
    p$data <- p$data[order(p$data$name, decreasing = TRUE), , drop = FALSE]

    out <- get_graph(p)
    idx <- match(igraph::V(out)$name, p$data$name)
    expect_equal(igraph::V(out)$x, p$data$x[idx])
    expect_equal(igraph::V(out)$y, p$data$y[idx])
    expect_equal(igraph::V(out)$name, letters[1:5])
})

test_that("get_graph ignores label as a node identifier", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk)
    p$data$label <- paste0("L", p$data$name)

    out <- get_graph(p)
    expect_equal(igraph::V(out)$name, letters[1:3])
    expect_false("label" %in% igraph::vertex_attr_names(out))
})

test_that("get_graph carries annotation columns from %<+%", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk) %<+%
        data.frame(name = letters[1:3], p.adjust = c(.1, .2, .3))

    out <- get_graph(p)
    expect_true("p.adjust" %in% igraph::vertex_attr_names(out))
    expect_equal(igraph::V(out)$p.adjust, c(.1, .2, .3))
})

test_that("get_graph does not overwrite existing vertex attributes", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    igraph::V(g)$size <- c(1, 2, 3)
    p <- ggplot(g, layout = igraph::layout_with_kk)
    p$data$size <- c(9, 9, 9)

    out <- get_graph(p)
    expect_equal(igraph::V(out)$size, c(1, 2, 3))
})

test_that("get_graph rejects non-ggtangle plots", {
    expect_error(
        get_graph(ggplot2::ggplot(mtcars)),
        "must be a network plot created by ggtangle"
    )
})

test_that("get_graph rejects graphs without unique node names", {
    g <- igraph::make_ring(3)
    p <- ggplot(g, layout = igraph::layout_with_kk)
    expect_error(get_graph(p), "graph must have a `name` vertex attribute")

    g2 <- igraph::make_ring(3)
    igraph::V(g2)$name <- c("a", "a", "b")
    p2 <- ggplot(g2, layout = igraph::layout_with_kk)
    p2$data$name <- c("a", "c", "b")
    expect_error(get_graph(p2), "`name` vertex attribute must be unique")
})

test_that("get_graph rejects plot data with extra rows", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk)
    extra <- p$data[1, , drop = FALSE]
    extra$name <- "extra"
    p$data <- rbind(p$data, extra)

    expect_error(get_graph(p), "rows that are not nodes of the graph")
})

test_that("write_network writes a graphml file that round-trips", {
    g <- igraph::make_ring(5)
    igraph::V(g)$name <- letters[1:5]
    p <- ggplot(g, layout = igraph::layout_with_kk)
    file <- tempfile(fileext = ".graphml")
    on.exit(unlink(file))

    out <- write_network(p, file)
    expect_s3_class(out, "igraph")
    expect_true(file.exists(file))

    back <- igraph::read_graph(file, format = "graphml")
    expect_equal(igraph::vcount(back), 5L)
    expect_equal(sort(igraph::V(back)$name), letters[1:5])
})

test_that("write_network handles factor annotations", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk) %<+%
        data.frame(name = letters[1:3], grp = factor(c("x", "y", "z")))
    file <- tempfile(fileext = ".graphml")
    on.exit(unlink(file))

    write_network(p, file)
    back <- igraph::read_graph(file, format = "graphml")
    expect_equal(igraph::V(back)$grp, c("x", "y", "z"))
})

test_that("write_network handles factor edge attributes", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    igraph::E(g)$grp <- factor(c("x", "y", "z"))
    p <- ggplot(g, layout = igraph::layout_with_kk)
    file <- tempfile(fileext = ".graphml")
    on.exit(unlink(file))

    write_network(p, file)
    back <- igraph::read_graph(file, format = "graphml")
    expect_equal(igraph::E(back)$grp, c("x", "y", "z"))
})

test_that("write_network writes dot and rejects lossy formats", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk)
    file <- tempfile(fileext = ".dot")
    on.exit(unlink(file))

    suppressWarnings(write_network(p, file, format = "dot"))
    expect_true(file.exists(file))
    expect_true(any(grepl("a", readLines(file, warn = FALSE), fixed = TRUE)))
    expect_error(write_network(p, file, format = "gml"), "should be one of")
    expect_error(write_network(p, file, format = "pajek"), "should be one of")
})

test_that("drag_network maps dragged coordinates by name", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    igraph::V(g)$color <- "black"
    p <- ggplot(g, layout = igraph::layout_with_kk)
    ## Deliberately put the rows in c, a, b order.
    p$data <- p$data[c(3, 1, 2), , drop = FALSE]

    initial <- cbind(1:3, c(1, 3, 2))
    ## Coordinates are returned in graph vertex order: a, b, c.
    dragged <- cbind(c(10, 20, 30), c(40, 50, 60))
    calls <- 0L
    testthat::local_mocked_bindings(
        tkplot = function(x) structure(list(), class = "tkplot"),
        tk_coords = function(x) {
            calls <<- calls + 1L
            if (calls == 1L) return(initial)
            if (calls == 2L) return(dragged)
            stop("tkplot closed")
        },
        .package = "ggtangle"
    )

    pp <- drag_network(p)
    expect_equal(igraph::V(get_graph(pp))$x, dragged[, 1])
    expect_equal(igraph::V(get_graph(pp))$y, dragged[, 2])
    idx <- match(letters[1:3], pp$data$name)
    expect_equal(pp$data$x[idx], dragged[, 1])
})

test_that("drag_network validates a user-supplied graph", {
    g <- igraph::make_ring(3)
    igraph::V(g)$name <- letters[1:3]
    p <- ggplot(g, layout = igraph::layout_with_kk)

    other <- igraph::make_ring(5)
    igraph::V(other)$name <- letters[1:5]
    expect_error(drag_network(p, g = other), "exactly one row per node")
})
