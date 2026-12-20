# Tests for geom_treespace / ggtreespace

test_that("ggtreespace plots tip traits in phylomorphospace coordinates", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)

    anc <- apply(td, 2, phytools::fastAnc, tree = ape::as.phylo(tr))
    expected <- rbind(td, anc)

    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, td))
    expect_equal(unname(p$data$x), unname(expected[, 1]), ignore_attr = TRUE)
    expect_equal(unname(p$data$y), unname(expected[, 2]), ignore_attr = TRUE)
})

test_that("ggtreespace works with node data", {
    nwk <- "(((((((OldCheston)CherryHinton)Newnham,CastleEnd,
  NewChesterton)NewMarketRoad)HistoricCenter)SturtonTown)RomseyTown)NewTown;"
    tr <- ape::read.tree(text = nwk)

    dt <- data.frame(
        xc = c(0.32, -0.05, 0.03, 0.07, 0.27, 0.15, 0.02, 0.2, -0.12, 0.17),
        yc = c(
            52.44, 52.37, 52.42, 52.22, 52.27, 52.27, 52.3, 52.33, 52.17,
            52.13
        )
    )
    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, dt))
    expect_equal(data.frame(xc = p$data$x, yc = p$data$y), dt,
        ignore_attr = TRUE)
})

test_that("ggtreespace reorders reversed tip rows when rownames match tip labels", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)
    ref <- suppressMessages(ggtreeSpace::ggtreespace(tr, td))

    rev_td <- td[rev(seq_len(nrow(td))), , drop = FALSE]
    rev <- suppressMessages(ggtreeSpace::ggtreespace(tr, rev_td))

    expect_equal(rev$data$x, ref$data$x, ignore_attr = TRUE)
    expect_equal(rev$data$y, ref$data$y, ignore_attr = TRUE)
})

test_that("ggtreespace accepts trait column names on a treedata object", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)
    tdf <- tibble::tibble(
        node = seq_len(ape::Ntip(tr)),
        t1 = td[, 1],
        t2 = td[, 2]
    )
    obj <- tidytree::treedata(phylo = tr, data = tdf)

    p <- suppressMessages(ggtreeSpace::ggtreespace(obj, c("t1", "t2")))
    ref <- suppressMessages(ggtreeSpace::ggtreespace(tr, td))

    expect_false(anyNA(p$data$x))
    expect_false(anyNA(p$data$y))
    expect_equal(p$data$x, ref$data$x, ignore_attr = TRUE)
    expect_equal(p$data$y, ref$data$y, ignore_attr = TRUE)
    expect_equal(p$labels$x, "t1")
    expect_equal(p$labels$y, "t2")
})

test_that("ggtreespace rejects invalid trait inputs", {
    set.seed(123)
    tr <- ape::rtree(10)
    ntip <- ape::Ntip(tr)

    expect_error(
        ggtreeSpace::ggtreespace(tr, data.frame(a = seq_len(ntip))),
        "At least two trait columns"
    )
    expect_error(
        ggtreeSpace::ggtreespace(tr, data.frame(
            a = letters[seq_len(ntip)],
            b = as.character(seq_len(ntip))
        )),
        "numeric"
    )
    expect_error(
        ggtreeSpace::ggtreespace(tr, data.frame(a = 1:3, b = 4:6)),
        "number of trait rows"
    )
})

test_that("ggtreespace returns a genuine ggtree object with correct angle and layers", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)

    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, td))
    expect_s3_class(p, "ggtree")
    expect_false(inherits(p, "ggtreeSpace"))
    expect_true(
        inherits(p$coordinates, "CoordFixed") ||
            isTRUE(p$coordinates$ratio == 1)
    )

    d <- p$data
    expect_false(anyNA(d$angle))
    expect_true(all(is.finite(d$angle)))
    ok <- !is.na(d$parent) & d$parent >= 1L & d$parent <= nrow(d)
    expected <- rep(NA_real_, nrow(d))
    expected[ok] <- atan2(
        d$y[d$parent[ok]] - d$y[ok],
        d$x[d$parent[ok]] - d$x[ok]
    ) * 180 / pi + 180
    expect_equal(d$angle[ok], expected[ok], ignore_attr = TRUE)

    expect_no_error(ggplot2::ggplot_build(suppressMessages(p + ggtree::geom_tippoint())))
})

test_that("geom_treespace returns a standard ggplot2 layer", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)

    layer <- ggtreeSpace::geom_treespace(tr, td)
    expect_s3_class(layer, "Layer")
    expect_no_error(ggplot2::ggplot_build(ggplot2::ggplot() + layer))
})
