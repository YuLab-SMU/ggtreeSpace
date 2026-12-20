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

test_that("ggtreespace accepts PCA objects and uses PC labels", {
    set.seed(123)
    tr <- ape::rtree(12)
    traits <- phytools::fastBM(tr, nsim = 5)
    pca <- stats::prcomp(traits, scale. = TRUE)

    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, pca))
    expect_match(p$labels$x, "^PC1 \\(")
    expect_match(p$labels$y, "^PC2 \\(")

    pca_rev <- pca
    pca_rev$x <- pca$x[rev(seq_len(nrow(pca$x))), , drop = FALSE]
    p_rev <- suppressMessages(ggtreeSpace::ggtreespace(tr, pca_rev))
    expect_equal(p$data$x, p_rev$data$x, ignore_attr = TRUE)
    expect_equal(p$data$y, p_rev$data$y, ignore_attr = TRUE)
})

test_that("ggtreespace accepts tidydr DrResult objects", {
    testthat::skip_if_not_installed("tidydr")
    set.seed(123)
    tr <- ape::rtree(12)
    traits <- phytools::fastBM(tr, nsim = 5)

    d <- tidydr::dr(traits, stats::prcomp)
    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, d))
    ref <- suppressMessages(ggtreeSpace::ggtreespace(tr, stats::prcomp(traits)))
    expect_equal(p$data$x, ref$data$x, ignore_attr = TRUE)
    expect_equal(p$data$y, ref$data$y, ignore_attr = TRUE)

    pd <- tidydr::dr(stats::dist(traits), ape::pcoa)
    p_pcoa <- suppressMessages(ggtreeSpace::ggtreespace(tr, pd))
    ref_pcoa <- suppressMessages(ggtreeSpace::ggtreespace(
        tr, ape::pcoa(stats::dist(traits))$vectors[, 1:2]
    ))
    expect_equal(p_pcoa$data$x, ref_pcoa$data$x, ignore_attr = TRUE)
    expect_equal(p_pcoa$data$y, ref_pcoa$data$y, ignore_attr = TRUE)
})

test_that("ggtreespace labels DrResult axes from method and eigenvalue semantics", {
    set.seed(123)
    tr <- ape::rtree(12)
    traits <- phytools::fastBM(tr, nsim = 5)
    pca <- stats::prcomp(traits)
    pct <- pca$sdev^2 / sum(pca$sdev^2) * 100
    d <- structure(
        list(
            drdata = as.data.frame(pca$x),
            eigenvalue = pca$sdev,
            eigenvalue_type = "sdev",
            method = "prcomp"
        ),
        class = "DrResult"
    )
    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, d))
    expect_identical(p$labels$x, sprintf("PC1 (%.1f%%)", pct[1]))
    expect_identical(p$labels$y, sprintf("PC2 (%.1f%%)", pct[2]))

    pcoa <- ape::pcoa(stats::dist(traits))
    eig <- pcoa$values$Eigenvalues
    d2 <- structure(
        list(
            drdata = as.data.frame(pcoa$vectors),
            eigenvalue = eig,
            eigenvalue_type = "variance",
            method = "pcoa"
        ),
        class = "DrResult"
    )
    p2 <- suppressMessages(ggtreeSpace::ggtreespace(tr, d2))
    expect_identical(p2$labels$x,
        sprintf("PCoA1 (%.1f%%)", eig[1] / sum(eig) * 100))
    expect_identical(p2$labels$y,
        sprintf("PCoA2 (%.1f%%)", eig[2] / sum(eig) * 100))

    d3 <- d
    d3$eigenvalue_type <- NULL
    d3$method <- "unknown"
    p3 <- suppressMessages(ggtreeSpace::ggtreespace(tr, d3))
    expect_identical(p3$labels$x, "Dim1")
    expect_identical(p3$labels$y, "Dim2")
})

test_that("ggtreespace rejects DrResult with fewer than two dimensions", {
    set.seed(123)
    tr <- ape::rtree(10)
    bad <- structure(
        list(drdata = data.frame(Dim1 = stats::rnorm(ape::Ntip(tr)))),
        class = "DrResult"
    )
    expect_error(
        ggtreeSpace::ggtreespace(tr, bad),
        "at least two dimensions"
    )
})

test_that("ggtreespace ci=TRUE adds confidence intervals for ancestral states", {
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)

    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, td, ci = TRUE))
    expect_true(all(c("xmin", "xmax", "ymin", "ymax") %in% names(p$data)))
    expect_no_error(ggplot2::ggplot_build(p + ggtree::geom_tippoint()))

    fitx <- phytools::fastAnc(tr, td[, 1], vars = TRUE, CI = TRUE)
    ids <- as.integer(names(fitx$ace))
    idx <- match(ids, p$data$node)
    expect_equal(p$data$xmin[idx], fitx$CI95[, 1], ignore_attr = TRUE)
    expect_equal(p$data$xmax[idx], fitx$CI95[, 2], ignore_attr = TRUE)

    all_nodes <- rbind(td, matrix(0, nrow = ape::Nnode(tr), ncol = 2))
    expect_error(
        ggtreeSpace::ggtreespace(tr, all_nodes, ci = TRUE),
        "Confidence intervals require tip-level trait data"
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

test_that("ggtreespace and geom_treespace support ggiraph interactive mode", {
    testthat::skip_if_not_installed("ggiraph")
    set.seed(123)
    tr <- ape::rtree(10)
    td <- phytools::fastBM(tr, nsim = 2)

    ggtree::ggtree_set_interactive()
    on.exit(ggtree::ggtree_unset_interactive(), add = TRUE)

    p <- suppressMessages(ggtreeSpace::ggtreespace(
        tr, td,
        mapping = ggplot2::aes(tooltip = node, data_id = node)
    ))
    widget <- withVisible(print(p))$value
    expect_s3_class(widget, "girafe")
    expect_true(grepl("data-id", widget$x$html[1], fixed = TRUE))

    layer <- ggplot2::ggplot() +
        ggtreeSpace::geom_treespace(
            tr, td,
            mapping = ggplot2::aes(tooltip = node, data_id = node)
        )
    expect_s3_class(ggiraph::girafe(ggobj = layer), "girafe")
})
