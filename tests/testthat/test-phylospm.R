# Tests for phylospm

test_that("phylospm builds a ggmatrix and leaves options(warn) unchanged", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)
    colnames(td) <- c("body", "tail", "limb")

    old_warn <- getOption("warn")
    p <- suppressMessages(ggtreeSpace::phylospm(tr, td))

    expect_s3_class(p, "ggmatrix")
    expect_identical(getOption("warn"), old_warn)
    expect_identical(p$xAxisLabels, c("body", "tail", "limb"))
    expect_identical(p$yAxisLabels, c("body", "tail", "limb"))
    expect_length(p$plots, 9L)
})


test_that("phylospm aligns trait rows by rownames to tree tip labels", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)
    colnames(td) <- c("body", "tail", "limb")

    p <- suppressMessages(ggtreeSpace::phylospm(tr, td))
    rev_td <- td[rev(seq_len(nrow(td))), , drop = FALSE]
    p_rev <- suppressMessages(ggtreeSpace::phylospm(tr, rev_td))

    expect_s3_class(p_rev, "ggmatrix")
    expect_equal(p$plots[[1]]$data, p_rev$plots[[1]]$data, ignore_attr = TRUE)
    expect_equal(p$plots[[4]]$data, p_rev$plots[[4]]$data, ignore_attr = TRUE)
})


test_that("phylospm accepts both horizontal and legacy horizonal labdir", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)
    colnames(td) <- c("body", "tail", "limb")

    p1 <- suppressMessages(ggtreeSpace::phylospm(
        tr, td,
        sptr.params = list(tiplab = TRUE, labdir = "horizontal")
    ))
    expect_s3_class(p1, "ggmatrix")

    p2 <- suppressMessages(ggtreeSpace::phylospm(
        tr, td,
        sptr.params = list(tiplab = TRUE, labdir = "horizonal")
    ))
    expect_s3_class(p2, "ggmatrix")
})


test_that("phylospm validates trait input", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)

    expect_error(
        suppressMessages(ggtreeSpace::phylospm(tr, td[1:3, , drop = FALSE])),
        "must equal the number of tree tips"
    )
    expect_error(
        suppressMessages(ggtreeSpace::phylospm(tr, data.frame(
            a = letters[seq_len(ape::Ntip(tr))],
            b = as.character(seq_len(ape::Ntip(tr)))
        ))),
        "must be numeric"
    )
})

test_that("phylospm supports diag, upper and lower panel types", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)
    colnames(td) <- c("a", "b", "c")

    p <- suppressMessages(ggtreeSpace::phylospm(
        tr, td,
        diag = "histogram", upper = "cor", lower = "treespace",
        bins = 5
    ))
    expect_length(p$plots, 9L)
    expect_no_error(ggplot2::ggplot_build(p$plots[[1]]))
    expect_no_error(ggplot2::ggplot_build(p$plots[[2]]))
    expect_no_error(ggplot2::ggplot_build(p$plots[[4]]))

    p2 <- suppressMessages(ggtreeSpace::phylospm(
        tr, td,
        diag = "density", upper = "none", lower = "cor"
    ))
    expect_no_error(ggplot2::ggplot_build(p2$plots[[1]]))
    expect_no_error(ggplot2::ggplot_build(p2$plots[[4]]))
})

test_that("phylospm supports grouping mapping and faceting from tree data", {
    testthat::skip_if_not_installed("GGally")

    set.seed(1)
    tr <- ape::rtree(6)
    td <- phytools::fastBM(tr, nsim = 3)
    colnames(td) <- c("a", "b", "c")
    tip_data <- data.frame(
        node = seq_len(ape::Ntip(tr)),
        group = rep(c("A", "B"), each = 3)
    )
    trg <- tidytree::full_join(tr, tip_data, by = "node")

    p <- suppressMessages(ggtreeSpace::phylospm(
        trg, td,
        upper = "cor", lower = "treespace",
        mapping = ggplot2::aes(color = group)
    ))
    expect_no_error(ggplot2::ggplot_build(p$plots[[4]]))

    pf <- suppressMessages(ggtreeSpace::phylospm(
        trg, td,
        diag = "density", upper = "cor", lower = "none",
        facet = ~ group
    ))
    expect_no_error(ggplot2::ggplot_build(pf$plots[[1]]))
    expect_no_error(ggplot2::ggplot_build(pf$plots[[2]]))
})
