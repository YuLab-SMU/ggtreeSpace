# phylomorphospace 的坐标计算与图层构造
# 所有坐标统一按节点编号 1..N 排列（N = Nnode(as.phylo(tr), internal.only = FALSE)）。

#' 从树与性状数据构造 phylomorphospace 绘图数据
#'
#' 内部辅助函数：把性状数据对齐到树的节点编号，必要时用 `phytools::fastAnc()`
#' 重建祖先性状，最后把节点坐标写入 fortify 数据的 `x`/`y` 列（这样后续可以
#' 直接套用 ggtree 的 `ggtree()` / `geom_tree()` 流程）。
#'
#' @param tr 一个 `phylo` 或 `treedata` 对象。
#' @param trait 性状数据：两列数值矩阵/数据框（行数为 Ntip 时重建祖先，
#'   行数为总节点数时直接按节点顺序使用），`treedata` 中两列的列名，
#'   `prcomp`/`princomp` 对象，或 `tidydr::dr()` 返回的 `DrResult` 对象。
#' @return fortify 后的树数据框，`x`/`y` 已替换为性状坐标，
#'   属性 `trait_names` 保存原始性状列名。
#' @importFrom ape as.phylo Ntip Nnode
#' @importFrom phytools fastAnc
#' @importFrom ggtree fortify
#' @noRd
.treespace_data <- function(tr, trait, ci = FALSE) {
    if (is.null(trait)) {
        stop("Trait data is required.", call. = FALSE)
    }
    if (!(inherits(tr, "phylo") || inherits(tr, "treedata"))) {
        stop("`tr` must be a `phylo` or `treedata` object.", call. = FALSE)
    }

    phy <- ape::as.phylo(tr)
    nt <- ape::Ntip(phy)
    nn <- ape::Nnode(phy, internal.only = FALSE)

    # 按节点编号排序，后面用 trd$node 直接索引坐标矩阵
    trd <- ggtree::fortify(tr)
    trd <- trd[order(trd$node), , drop = FALSE]

    # ---- 支持 PCA/PCoA 投影对象 ----
    pca_names <- NULL
    if (inherits(trait, "prcomp")) {
        if (is.null(trait$x) || ncol(trait$x) < 2) {
            stop("A `prcomp` object must contain at least two principal components.",
                call. = FALSE)
        }
        pct <- trait$sdev^2 / sum(trait$sdev^2) * 100
        pca_names <- sprintf("PC%d (%.1f%%)", 1:2, pct[1:2])
        trait <- trait$x[, 1:2, drop = FALSE]
    } else if (inherits(trait, "princomp")) {
        if (is.null(trait$scores) || ncol(trait$scores) < 2) {
            stop("A `princomp` object must contain at least two components.",
                call. = FALSE)
        }
        pct <- trait$sdev^2 / sum(trait$sdev^2) * 100
        pca_names <- sprintf("PC%d (%.1f%%)", 1:2, pct[1:2])
        trait <- trait$scores[, 1:2, drop = FALSE]
    } else if (inherits(trait, "DrResult")) {
        pca_names <- dr_axis_labels(trait)
        trait <- as.matrix(trait$drdata[, 1:2, drop = FALSE])
    }

    # ---- 统一成两列数值矩阵 + 原始列名 ----
    if (is.character(trait)) {
        if (length(trait) < 2) {
            stop("At least two trait names are needed.", call. = FALSE)
        }
        trait_names <- trait[1:2]
        if (!all(trait_names %in% names(trd))) {
            stop("Traits must be columns of the tree data.", call. = FALSE)
        }
        raw <- as.matrix(as.data.frame(trd)[, trait_names, drop = FALSE])
    } else if (is.matrix(trait) || is.data.frame(trait)) {
        if (ncol(trait) < 2) {
            stop("At least two trait columns are needed.", call. = FALSE)
        }
        if (ncol(trait) > 2) {
            warning("Only the first 2 columns of the trait data will be used.",
                call. = FALSE)
        }
        raw <- as.matrix(trait[, 1:2, drop = FALSE])
        if (!is.null(pca_names)) {
            trait_names <- pca_names
        } else {
            trait_names <- colnames(trait)
            if (is.null(trait_names) || length(trait_names) < 2 ||
                anyNA(trait_names[1:2]) || any(trait_names[1:2] == "")) {
                trait_names <- c("x", "y")
            } else {
                trait_names <- trait_names[1:2]
            }
        }
    } else {
        stop("`trait` must be a numeric matrix/data.frame with two columns, ",
            "or a character vector of two trait column names.", call. = FALSE)
    }

    if (!is.numeric(raw)) {
        converted <- apply(raw, 2, function(x) suppressWarnings(as.numeric(x)))
        if (!is.matrix(converted)) {
            converted <- matrix(converted, nrow = nrow(raw))
        }
        if (any(is.na(converted) & !is.na(raw))) {
            stop("Trait data must be numeric.", call. = FALSE)
        }
        raw <- converted
    }
    storage.mode(raw) <- "double"

    # treedata 列名路径：fortify 后可能只有 tips 有值、内部节点全 NA
    if (is.character(trait) && !all(is.finite(raw))) {
        tip <- trd$isTip
        if (!all(is.finite(raw[tip, , drop = FALSE])) ||
            any(is.finite(raw[!tip, , drop = FALSE]))) {
            stop("Trait values must be present for all tips, and either for ",
                "all internal nodes or for none of them.", call. = FALSE)
        }
        raw <- raw[tip, , drop = FALSE]
        rownames(raw) <- phy$tip.label
    }

    nr <- nrow(raw)
    if (nr == 0) {
        stop("The input trait data must be non-empty.", call. = FALSE)
    }
    if (!all(is.finite(raw))) {
        stop("Trait data must contain only finite numeric values.", call. = FALSE)
    }
    if (nr != nt && nr != nn) {
        stop("The number of trait rows must equal Ntip(tree) or the total ",
            "number of nodes.", call. = FALSE)
    }

    if (nr == nn) {
        if (isTRUE(ci)) {
            stop("Confidence intervals require tip-level trait data.", call. = FALSE)
        }
        coords <- raw
    } else {
        # 若行名是 tip.label 的一个排列，先按树 tip 顺序重排行
        rn <- rownames(raw)
        if (!is.null(rn) && !anyDuplicated(rn) && setequal(rn, phy$tip.label)) {
            raw <- raw[match(phy$tip.label, rn), , drop = FALSE]
        }
        # 对齐到树 tip 顺序后，用 tip.label 作为名字调用 fastAnc
        rownames(raw) <- phy$tip.label
        if (isTRUE(ci)) {
            fit1 <- phytools::fastAnc(phy, raw[, 1], vars = TRUE, CI = TRUE)
            fit2 <- phytools::fastAnc(phy, raw[, 2], vars = TRUE, CI = TRUE)
            anc <- matrix(c(fit1$ace, fit2$ace), ncol = 2)
            ci1 <- fit1$CI95
            ci2 <- fit2$CI95
            if (!is.null(names(fit1$ace))) {
                rownames(anc) <- names(fit1$ace)
            }
        } else {
            anc <- apply(raw, 2, phytools::fastAnc, tree = phy)
            anc <- as.matrix(anc)
        }
        if (!is.null(rownames(anc))) {
            node_id <- suppressWarnings(as.integer(rownames(anc)))
            if (!anyNA(node_id)) {
                ord <- order(node_id)
                anc <- anc[ord, , drop = FALSE]
                if (isTRUE(ci)) {
                    ci1 <- ci1[ord, , drop = FALSE]
                    ci2 <- ci2[ord, , drop = FALSE]
                }
            }
        }
        coords <- rbind(raw, anc)
        if (isTRUE(ci)) {
            bounds <- rbind(
                cbind(raw[, 1], raw[, 1]),
                ci1
            )
            bounds_y <- rbind(
                cbind(raw[, 2], raw[, 2]),
                ci2
            )
            colnames(bounds) <- c("min", "max")
            colnames(bounds_y) <- c("min", "max")
        }
    }

    coords <- as.matrix(coords)
    if (nrow(coords) != nn) {
        stop("Failed to reconstruct node coordinates of the expected length.",
            call. = FALSE)
    }

    # 直接把性状坐标写进 ggtree 标准坐标列 x/y，后续图层全部走 ggtree 默认 mapping
    trd$x <- as.numeric(coords[trd$node, 1])
    trd$y <- as.numeric(coords[trd$node, 2])
    if (isTRUE(ci)) {
        trd$xmin <- as.numeric(bounds[trd$node, 1])
        trd$xmax <- as.numeric(bounds[trd$node, 2])
        trd$ymin <- as.numeric(bounds_y[trd$node, 1])
        trd$ymax <- as.numeric(bounds_y[trd$node, 2])
    }

    # 在性状空间中重算枝长为节点与父节点的欧氏距离
    parent_idx <- match(trd$parent, trd$node)
    parent_idx[is.na(parent_idx)] <- which(is.na(parent_idx))
    trd$branch.length <- sqrt(
        (trd$x - trd$x[parent_idx])^2 +
        (trd$y - trd$y[parent_idx])^2
    )

    attr(trd, "trait_names") <- trait_names
    trd
}


## tidydr::dr() 结果的坐标取前两维，轴标签结合 `method` 和
## `eigenvalue_type`：`"sdev"` 时按 eigenvalue^2 / sum 计算方差解释率，
## `"variance"` 时按 eigenvalue / sum 计算（仅在所有特征值非负时）；
## 旧版 tidydr（没有这两个字段）退回 Dim1/Dim2。
dr_axis_labels <- function(trait) {
    drdata <- trait$drdata
    if (is.null(drdata) || !(is.matrix(drdata) || is.data.frame(drdata)) ||
        ncol(drdata) < 2L) {
        stop("A `DrResult` object must contain at least two dimensions.",
             call. = FALSE)
    }

    method <- trait$method
    if (is.null(method) || length(method) != 1L || is.na(method)) {
        method <- ""
    }
    prefix <- switch(method,
        prcomp = "PC",
        princomp = "PC",
        pcoa = "PCoA",
        "Dim"
    )

    eig <- trait$eigenvalue
    pct <- NULL
    if (!is.null(eig) && length(eig) >= 2L && all(is.finite(eig))) {
        if (identical(trait$eigenvalue_type, "sdev") && sum(eig^2) > 0) {
            pct <- eig^2 / sum(eig^2) * 100
        } else if (identical(trait$eigenvalue_type, "variance") &&
                   all(eig >= 0) && sum(eig) > 0) {
            pct <- eig / sum(eig) * 100
        }
    }

    if (!is.null(pct)) {
        sprintf("%s%d (%.1f%%)", prefix, 1:2, pct[1:2])
    } else {
        sprintf("%s%d", prefix, 1:2)
    }
}


#' A layer of phylomorphospace
#'
#' 直接返回一个标准 ggplot2 图层（由 `ggtree::geom_tree()` 构造），
#' 可像普通图层一样用 `+` 添加到 ggplot 对象上。默认 `layout = "equal_angle"`
#' 绘制节点间的直线段。交互式图形可使用 ggtree 的 ggiraph 集成：在
#' `mapping` 中映射 `tooltip` 和 `data_id`，并用 `ggtree::ggtree_set_interactive()`
#' 或 `ggiraph::girafe()` 输出交互式图形。
#'
#' @param tr a tree object. This should be an object of class that is
#'           compatible with `ggtree`, typically an object of class
#'           `phylo` or `treedata`.
#' @param trait Trait data as a data frame or matrix, where each row
#' represents a tree tip or node.
#'
#'     For data matching the number of tips, ancestral traits are reconstructed
#'     for internal nodes.
#'
#'     For data equal to the total number of nodes, values are directly used as
#'     node coordinates. A `prcomp` or `princomp` object is also accepted, in
#'     which case the first two principal components are used and the axis
#'     labels include the percentage of variance explained. A `DrResult` from
#'     `tidydr::dr()` is accepted as well; its first two dimensions are used
#'     and the axis labels report the method and, when available, the
#'     percentage of variance explained.
#' @param mapping aesthetic mapping
#' @param layout ggtree layout name, default `"equal_angle"`.
#' @param ... additional parameters for customization with `geom_tree`. Please
#' use `?ggtree::geom_tree` for more information.
#'
#' @return a standard ggplot2 layer (from `ggtree::geom_tree()`).
#' @export
#'
#' @importFrom ggtree geom_tree
#'
#' @examples
#' library(ggplot2)
#' library(ggtree)
#' library(phytools)
#'
#' tr <- rtree(10)
#' a <- fastBM(tr, nsim = 2)
#'
#' p <- ggplot() +
#'     geom_treespace(tr, a)
geom_treespace <- function(tr, trait, mapping = NULL, layout = "equal_angle", ...) {
    trd <- .treespace_data(tr, trait)
    ggtree::geom_tree(data = trd, mapping = mapping, layout = layout, ...)
}
