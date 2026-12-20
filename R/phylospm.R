#' @title Plot phylogenetic scatterplot matrix.
#'
#' @description  This function creates a scatterplot matrix for comparing
#' multiple continuous traits mapped onto the same phylogenetic tree,
#' providing a visual representation of trait correlations and
#' evolutionary patterns.
#' @usage phylospm(
#' tr,
#' traits = NULL,
#' title = NULL,
#' xAxisLabels = NULL,
#' yAxisLabels = NULL,
#' tr.params = list(size = 1, colors = NULL, panel.grid = TRUE),
#' sptr.params = list(tippoint = TRUE, tiplab = FALSE, labdir = "horizontal",
#'                     panel.grid = TRUE)
#' )
#' @param tr A phylogenetic tree
#' @param traits A data frame containing multiple column of trait data
#' @param title Set the title for the phylogenetic scatterplot matrix
#' @param xAxisLabels Set the label of the x axis
#' @param yAxisLabels Set the label of the y axis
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
#' @importFrom ggtree ggtree
#' @importFrom ggtree geom_tippoint
#' @importFrom ggtree geom_tiplab
#' @importFrom rlang sym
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
    anc <- apply(aligned_traits, 2, phytools::fastAnc, tree = tr_phylo)
    ftrd <- trd |>
        cbind(rbind(aligned_traits, anc))

    plst <- list()
    n <- 0
    for (i in seq_len(nc)) {
        for (j in seq_len(nc)) {
            n <- n + 1
            if (i == j) {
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
                plst[[n]] <- p
            }
            if (i != j) {
                panel_data <- aligned_traits[, c(j, i), drop = FALSE]
                p <- ggtreespace(tr, panel_data) +
                    # ggtreespace() labels panels with the internal V names;
                    # replace them with the user's original trait names.
                    ggplot2::labs(x = orig_names[j], y = orig_names[i]) +
                    theme_treespace2()

                p <- lim_set(p, panel_data)

                if (new.sptr.params$tippoint) {
                    p <- p + geom_tippoint()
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


                plst[[n]] <- p
            }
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
