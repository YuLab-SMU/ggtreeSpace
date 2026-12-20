# Tests for geom_tsheatmap / make_hm_data

test_that("make_hm_data supports external data frames and in-plot trait columns", {
    # tidytree 的 tbl_tree 校验提示由 cli_alert_info 发出，不受 suppressMessages 控制
    withr::local_options(list(check.tbl_tree.verbose = FALSE))
    set.seed(123)
    tr <- ape::rtree(15)
    trd <- ggtree::fortify(tr)
    tdex <- data.frame(
        z = phytools::fastBM(tr, nsim = 1, bounds = c(0, Inf)),
        node = seq_len(ape::Ntip(tr))
    )
    trd2 <- trd
    trd2$z <- tdex$z[match(trd2$node, tdex$node)]

    data1 <- suppressMessages(ggtreeSpace:::make_hm_data(trd, tdex, 0.01))
    data2 <- suppressMessages(ggtreeSpace:::make_hm_data(trd2, "z", 0.01))

    expect_identical(data2, data1)
})


test_that("make_hm_data keeps internal nodes whose label is NA", {
    withr::local_options(list(check.tbl_tree.verbose = FALSE))
    set.seed(123)
    tr <- ape::rtree(15)
    trd <- ggtree::fortify(tr)
    # 内部节点的 label 通常为 NA；整行 na.omit() 会静默丢掉它们的 trait 值
    expect_true(anyNA(trd$label))

    zall <- data.frame(
        z = stats::rnorm(nrow(trd)),
        node = seq_len(nrow(trd))
    )
    d <- suppressMessages(ggtreeSpace:::make_hm_data(trd, zall, 0.1))
    expect_s3_class(d, "data.frame")
    expect_true(all(c("x", "y", "z") %in% names(d)))
    expect_true(is.numeric(d$x))
    expect_true(is.numeric(d$y))
    expect_true(is.numeric(d$z))
    expect_gt(nrow(d), 0)

    # 无关的 NA 列不应导致整行被丢弃
    trd2 <- trd
    trd2$.unrelated_na <- NA_real_
    d2 <- suppressMessages(ggtreeSpace:::make_hm_data(trd2, zall, 0.1))
    expect_equal(d2, d, ignore_attr = TRUE)
})


test_that("make_hm_data validates trait input and interpolation resolution", {
    withr::local_options(list(check.tbl_tree.verbose = FALSE))
    set.seed(123)
    tr <- ape::rtree(15)
    trd <- ggtree::fortify(tr)
    tdex <- data.frame(
        z = phytools::fastBM(tr, nsim = 1, bounds = c(0, Inf)),
        node = seq_len(ape::Ntip(tr))
    )
    trd2 <- trd
    trd2$z <- tdex$z[match(trd2$node, tdex$node)]

    expect_error(
        ggtreeSpace:::make_hm_data(trd, data.frame(node = seq_len(ape::Ntip(tr))), 0.1),
        "at least one trait column"
    )
    expect_error(
        ggtreeSpace:::make_hm_data(trd2, "not_a_trait", 0.1),
        "do not contain this trait"
    )
    expect_error(
        ggtreeSpace:::make_hm_data(trd2, "z", 0.0001),
        "too large"
    )
})


test_that("geom_tscontour returns a contour layer that builds on either side of %<+%", {
    testthat::skip_if_not_installed("interp")
    # %<+% 触发 tidytree 的 tbl_tree 检查提示（cli_alert_info 不受 suppressMessages 控制）
    withr::local_options(list(check.tbl_tree.verbose = FALSE))

    set.seed(123)
    tr <- ape::rtree(15)
    td <- phytools::fastBM(tr, nsim = 2, bounds = c(0, Inf))
    tdex <- data.frame(
        z = phytools::fastBM(tr, nsim = 1, bounds = c(0, Inf)),
        node = seq_len(ape::Ntip(tr))
    )

    layer <- ggtreeSpace::geom_tscontour("z", resolution = 0.1)
    expect_s3_class(layer, "LayerInstance")
    expect_true(is.function(layer$data))
    expect_equal(layer$stat_params$bins, 24)

    p <- suppressMessages(ggtreespace(tr, td))

    # 热map 在数据注解之后添加
    expect_no_error(suppressMessages(suppressWarnings(
        ggplot2::ggplot_build(
            ggtree::`%<+%`(p, tdex) + ggtreeSpace::geom_tscontour("z", resolution = 0.1)
        )
    )))
    # 图层先于数据注解添加
    expect_no_error(suppressMessages(suppressWarnings(
        ggplot2::ggplot_build(
            ggtree::`%<+%`(p + ggtreeSpace::geom_tscontour("z", resolution = 0.1), tdex)
        )
    )))
})

test_that("geom_tsheatmap is a deprecated alias of geom_tscontour", {
    expect_warning(
        layer <- ggtreeSpace::geom_tsheatmap("z", resolution = 0.1),
        "deprecated"
    )
    expect_s3_class(layer, "LayerInstance")
})

test_that("geom_tsdensity returns a standard 2D density layer", {
    set.seed(123)
    tr <- ape::rtree(30)
    td <- phytools::fastBM(tr, nsim = 2)
    p <- suppressMessages(ggtreeSpace::ggtreespace(tr, td))

    layer <- ggtreeSpace::geom_tsdensity()
    expect_s3_class(layer, "Layer")
    expect_no_error(suppressWarnings({
        ggplot2::ggplot_build(p + layer)
    }))
})
