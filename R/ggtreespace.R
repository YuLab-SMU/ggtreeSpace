#' @title Plot phylomorphospace
#'
#' @description This function plots a phylomorphospace by mapping a tree
#' object onto a vector space like morphospace. The trait coordinates are
#' placed in the tree data's `x`/`y` columns and plotted through ggtree's
#' standard `ggtree()`/`geom_tree()` pipeline, so all ggtree annotation layers
#' and data integration via `%<+%` work as usual.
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
#' @param mapping aesthetic mapping
#' @param layout ggtree layout name, default `"equal_angle"`.
#' @param ... additional parameters for customization with `ggtree`. Please
#' use `?ggtree::ggtree` for more information.
#' @return a `ggtree` object.
#' @importFrom ggtree ggtree
#' @importFrom ggplot2 labs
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
ggtreespace <- function(tr, trait, mapping = NULL, layout = "equal_angle", ...) {
    trd <- .treespace_data(tr, trait)
    trait_names <- attr(trd, "trait_names")

    ggtree::ggtree(
        trd,
        mapping = mapping,
        layout = layout,
        ...
    ) +
        theme_treespace() +
        ggplot2::labs(x = trait_names[1], y = trait_names[2])
}
