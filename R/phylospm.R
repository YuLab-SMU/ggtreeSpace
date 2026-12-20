#' @title Plot phylogenetic scatterplot matrix
#'
#' @description This function creates a scatterplot matrix for comparing
#' multiple continuous traits mapped onto the same phylogenetic tree,
#' providing a visual representation of trait correlations and
#' evolutionary patterns.
#' @param tr A phylogenetic tree
#' @param traits A data frame or matrix containing multiple columns of trait
#'   data
#' @param title Set the title for the phylogenetic scatterplot matrix
#' @param xAxisLabels Set the label of the x axis
#' @param yAxisLabels Set the label of the y axis
#' @param diag Panel type on the diagonal: `"tree"` (branches coloured by the
#'   trait), `"density"`, `"histogram"` (`"hist"` is accepted as an alias), or
#'   `"none"`.
#' @param upper Panel type above the diagonal: `"treespace"`, `"cor"` or
#'   `"none"`.
#' @param lower Panel type below the diagonal: `"treespace"`, `"cor"` or
#'   `"none"`.
#' @param mapping Optional aesthetic mapping for tip points in the
#'   `"treespace"` panels, for example `aes(color = group)`. The mapped columns
#'   must be present in the tree data (for example after
#'   `tidytree::full_join()`).
#' @param cor.method Correlation method for `"cor"` panels, passed to
#'   `stats::cor()`.
#' @param bins Number of bins for `"histogram"` diagonal panels.
#' @param facet Optional formula or character vector passed to
#'   `ggplot2::facet_wrap()` for each panel. Facet variables must be available
#'   in the tree/tip data.
#' @param tr.params List of parameters to customize the phylogenetic tree
#' with continuous trait mapping as continuous colors on the branch.
#'
#' Users can add tip point, add tip label, set tip label direction and set
#' background gird.
#' @param sptr.params List of parameters to customize the phylomorphospaces.
#' Users can add tip point, add tip label, set tip label direction and set
#' background gird.
#'
#' @return A \code{GGally::ggmatrix} object containing the phylogenetic
#' scatterplot matrix.
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 scale_color_gradientn
#' @importFrom ggplot2 coord_cartesian
#' @importFrom ggplot2 facet_wrap
#' @importFrom ggtree ggtree
#' @importFrom ggtree geom_tippoint
#' @importFrom ggtree geom_tiplab
#' @importFrom rlang sym .data
#'
#'
#' @examples
#' library(ggtree)
#' library(phytools)
#' library(ggtreeSpace)
#'
#' tr <- rtree(10)
#' a <- fastBM(tr, nsim = 4)
#'
#' phylospm(tr, a)
#' @export
phylospm <- function(tr, traits = NULL, title = NULL,
                     xAxisLabels = NULL, yAxisLabels = NULL,
                     diag = c("tree", "density", "histogram", "hist", "none"),
                     upper = c("treespace", "cor", "none"),
                     lower = c("treespace", "cor", "none"),
                     mapping = NULL,
                     cor.method = c("pearson", "spearman", "kendall"),
                     bins = 30,
                     facet = NULL,
                     tr.params = list(
                         size = 1,
                         colors = NULL,
                         panel.grid = TRUE
                     ),
                     sptr.params = list(
                         tippoint = TRUE,
                         tiplab = FALSE,
                         labdir = "horizontal",
                         panel.grid = TRUE
                     )) {
    message("Preparing phylogenetic scatterplot matrix, please wait...\n")

    if (is.null(traits)) {
        stop("Traits data is required.")
    }

    if (!is.data.frame(traits) && !is.matrix(traits)) {
        stop("The input traits data must be a data frame or matrix.")
    }

    tr_phylo <- ape::as.phylo(tr)
    ntip <- ape::Ntip(tr_phylo)
    traits_mat <- as.matrix(traits)

    if (!is.numeric(traits_mat)) {
        stop("The input traits data must be numeric.")
    }
    if (nrow(traits) != ntip) {
        stop(sprintf(
            "The number of trait rows (%d) must equal the number of tree tips (%d).",
            nrow(traits), ntip
        ))
    }

    diag <- match.arg(diag)
    if (diag == "hist") diag <- "histogram"
    upper <- match.arg(upper)
    lower <- match.arg(lower)
    cor.method <- match.arg(cor.method)
    if (!is.numeric(bins) || length(bins) != 1L || bins < 1) {
        stop("`bins` must be a single positive number.")
    }

    nc <- ncol(traits)
    orig_names <- colnames(traits)
    if (is.null(orig_names)) {
        orig_names <- paste0("V", seq_len(nc))
    }

    # Internal copy with V1..Vnc names for ggplot/ggtree mapping; keep the
    # user's original names separately for the axis labels.
    plot_traits <- traits_mat
    colnames(plot_traits) <- paste0("V", seq_len(nc))

    # Align trait rows to the tree tip order so fastAnc and fortify() row-bind
    # by position are both correct.
    tip_labels <- tr_phylo$tip.label
    trait_rownames <- rownames(traits)
    if (!is.null(trait_rownames) && all(tip_labels %in% trait_rownames)) {
        aligned_traits <- plot_traits[match(tip_labels, trait_rownames), ,
                                      drop = FALSE]
    } else {
        # No usable names: assume input rows are already in tree tip order.
        aligned_traits <- plot_traits
    }
    rownames(aligned_traits) <- tip_labels

    default.tr.params <- list(
        size = 1,
        colors = c("red", "orange", "green", "cyan", "blue"),
        panel.grid = TRUE
    )
    # NULL entries (e.g. colors = NULL in the signature) mean "use the
    # default"; drop them so modifyList does not erase the merged defaults.
    tr.params <- tr.params[!vapply(tr.params, is.null, logical(1))]
    new.tr.params <- utils::modifyList(default.tr.params, tr.params)

    default.sptr.params <- list(
        tippoint = TRUE,
        tiplab = FALSE,
        labdir = "horizontal",
        panel.grid = TRUE
    )
    new.sptr.params <- utils::modifyList(default.sptr.params, sptr.params)

    if (is.null(title)) {
        title <- "Phylogenetic Scatterplot Matrix"
    }
    if (is.null(xAxisLabels)) {
        xAxisLabels <- orig_names
    }
    if (is.null(yAxisLabels)) {
        yAxisLabels <- orig_names
    }

    trd <- ggtree::fortify(tr)
    trd <- trd[order(trd$node), , drop = FALSE]
    tip_data <- trd[trd$isTip, , drop = FALSE]
    tip_data <- tip_data[match(tip_labels, tip_data$label), , drop = FALSE]

    anc <- apply(aligned_traits, 2, phytools::fastAnc, tree = tr_phylo)
    ftrd <- trd |>
        cbind(rbind(aligned_traits, anc))

    plst <- list()
    n <- 0
    for (i in seq_len(nc)) {
        for (j in seq_len(nc)) {
            n <- n + 1
            if (i == j) {
                if (diag == "none") {
                    p <- ggplot2::ggplot() + ggplot2::theme_void()
                    plst[[n]] <- p
                    next
                }
                if (diag == "tree") {
                    suppressMessages(
                        p <- ggtree(
                            ftrd,
                            mapping = aes(color = !!sym(paste0("V", i))),
                            continuous = "color", size = new.tr.params$size
                        ) +
                            scale_color_gradientn(
                                colors = new.tr.params$colors
                            ) +
                            coord_cartesian(default = TRUE) +
                            theme_treespace2()
                    )
                    p <- p + coordtrans(p, aligned_traits[, i])
                    if (new.tr.params$panel.grid) {
                        p <- p + theme_bw()
                    }
                } else {
                    df <- data.frame(value = as.numeric(aligned_traits[, i]))
                    extra <- tip_data[, setdiff(names(tip_data), "value"),
                        drop = FALSE]
                    df <- cbind(df, extra)
                    if (diag == "density") {
                        p <- ggplot2::ggplot(df,
                            aes(x = .data$value)) +
                            ggplot2::geom_density()
                    } else {
                        p <- ggplot2::ggplot(df,
                            aes(x = .data$value)) +
                            ggplot2::geom_histogram(bins = bins)
                    }
                    p <- p + theme_treespace2()
                    if (new.tr.params$panel.grid) {
                        p <- p + theme_bw()
                    }
                }
            } else {
                type <- if (i < j) upper else lower
                if (type == "none") {
                    p <- ggplot2::ggplot() + ggplot2::theme_void()
                    plst[[n]] <- p
                    next
                }
                if (type == "cor") {
                    df <- data.frame(
                        x = as.numeric(aligned_traits[, j]),
                        y = as.numeric(aligned_traits[, i])
                    )
                    extra <- tip_data[, setdiff(names(tip_data), names(df)),
                        drop = FALSE]
                    df <- cbind(df, extra)
                    r <- stats::cor(df$x, df$y, method = cor.method,
                        use = "complete.obs")
                    p <- ggplot2::ggplot(df, aes(x = .data$x, y = .data$y)) +
                        ggplot2::geom_blank() +
                        ggplot2::annotate("text",
                            x = mean(range(df$x, na.rm = TRUE)),
                            y = mean(range(df$y, na.rm = TRUE)),
                            label = sprintf("r = %.2f", r),
                            size = 4) +
                        theme_treespace2()
                    if (new.sptr.params$panel.grid) {
                        p <- p + theme_bw()
                    }
                } else {
                    panel_data <- aligned_traits[, c(j, i), drop = FALSE]
                    p <- ggtreespace(tr, panel_data) +
                        # ggtreespace() labels panels with the internal V names;
                        # replace them with the user's original trait names.
                        ggplot2::labs(x = orig_names[j], y = orig_names[i]) +
                        theme_treespace2()

                    p <- lim_set(p, panel_data)

                    if (new.sptr.params$tippoint) {
                        p <- p + geom_tippoint(mapping = mapping)
                    }

                    if (new.sptr.params$panel.grid) {
                        p <- p + theme_bw()
                    }

                    if (new.sptr.params$tiplab) {
                        if (new.sptr.params$labdir %in% c("horizontal", "horizonal")) {
                            p <- p + geom_tiplab(angle = 0)
                        }
                        if (new.sptr.params$labdir == "radial") {
                            p <- p + geom_tiplab()
                        }
                    }
                }
            }

            if (!is.null(facet)) {
                p <- p + ggplot2::facet_wrap(facet)
            }

            plst[[n]] <- p
        }
    }

    spm <- GGally::ggmatrix(plst,
        nc, nc,
        title = title,
        xAxisLabels = xAxisLabels,
        yAxisLabels = yAxisLabels
    )

    return(spm)
}
