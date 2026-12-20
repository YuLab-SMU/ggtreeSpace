#' @title Plot phylomorphospace
#'
#' @description This function plots a phylomorphospace by mapping a tree
#' object onto a vector space like morphospace. The trait coordinates are
#' placed in the tree data's `x`/`y` columns and plotted through ggtree's
#' standard `ggtree()`/`geom_tree()` pipeline, so all ggtree annotation layers
#' and data integration via `%<+%` work as usual. Interactive graphics use
#' ggtree's ggiraph integration: enable it with `ggtree::ggtree_set_interactive()`
#' and map `tooltip` and `data_id` in `mapping`.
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
#'     node coordinates.
#'
#'     For a `treedata` object, a character vector of two column names is also
#'     accepted; tip-only columns are completed with reconstructed ancestors.
#'     A `prcomp` or `princomp` object is also accepted, using the first two
#'     principal components. A `DrResult` from `tidydr::dr()` is accepted as
#'     well, using its first two dimensions and the method recorded there for
#'     the axis labels.
#' @param mapping aesthetic mapping
#' @param layout ggtree layout name, default `"equal_angle"`.
#' @param ci logical. If `TRUE`, reconstruct 95% confidence intervals for
#'   ancestral states with `phytools::fastAnc(..., vars = TRUE, CI = TRUE)` and
#'   add horizontal and vertical error bars to the plot. This requires
#'   tip-level trait data.
#' @param ... additional parameters for customization with `ggtree`. Please
#' use `?ggtree::ggtree` for more information.
#' @return a `ggtree` object.
#' @importFrom ggtree ggtree
#' @importFrom ggplot2 labs geom_errorbar
#' @importFrom rlang .data
#' @examples
#' library(ggtree)
#' library(phytools)
#' library(ggtreeSpace)
#'
#' tr <- rtree(15)
#' td <- fastBM(tr, nsim = 2)
#' ggtreespace(tr, td) +
#'     geom_tippoint()
#'
#' @export
ggtreespace <- function(tr, trait, mapping = NULL, layout = "equal_angle",
                       ci = FALSE, ...) {
    trd <- .treespace_data(tr, trait, ci = ci)
    trait_names <- attr(trd, "trait_names")

    p <- ggtree::ggtree(
        trd,
        mapping = mapping,
        layout = layout,
        ...
    ) +
        theme_treespace() +
        ggplot2::labs(x = trait_names[1], y = trait_names[2])

    if (isTRUE(ci)) {
        p <- p +
            ggplot2::geom_errorbar(
                ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, y = .data$y),
                orientation = "y", width = 0, alpha = 0.4
            ) +
            ggplot2::geom_errorbar(
                ggplot2::aes(ymin = .data$ymin, ymax = .data$ymax, x = .data$x),
                width = 0, alpha = 0.4
            )
    }

    p
}
