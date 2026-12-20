#' Add a filled contour layer of trait values in treespace
#'
#' Interpolate a trait over the morphospace and draw filled contour levels.
#' The layer data is computed at build time, so the layer works on either side
#' of `%<+%` annotation.
#'
#' @param trait trait data. It can be either a data frame with node numbers
#' and trait, or a trait name present in the plot data.
#' @param resolution resolution of the interpolation grid
#' @param bins number of contour bins
#' @param ... additional parameters for `geom_contour_filled`. Please
#' use `?ggplot2::geom_contour_filled` for more information.
#'
#' @return A standard ggplot2 layer (`Layer` object) from
#'   `ggplot2::geom_contour_filled()`; the contour data is computed at build
#'   time, so the layer works on either side of `%<+%` annotation.
#' @examples
#'
#' library(ggtree)
#' library(phytools)
#' library(ggplot2)
#' library(ggtreeSpace)
#'
#' tr <- rtree(15)
#' td <- fastBM(tr, nsim = 2, bounds = c(0, Inf))
#' tdex <- data.frame(
#'     z = fastBM(tr, nsim = 1, bounds = c(0, Inf)),
#'     node = 1:15
#' )
#' p <- ggtreespace(tr, td)
#' p %<+% tdex +
#'     geom_tippoint() +
#'     geom_tscontour(trait = "z", alpha = 0.7, resolution = 0.01, bins = 24) +
#'     theme_treespace2()
#' @export
#' @importFrom ggplot2 geom_contour_filled aes after_stat
#' @importFrom rlang .data
geom_tscontour <- function(trait, resolution = 0.001, bins = 24, ...) {
    ggplot2::geom_contour_filled(
        data = function(d) make_hm_data(d, trait, resolution),
        mapping = aes(
            x = .data$x, y = .data$y, z = .data$z,
            fill = after_stat(.data$level)
        ),
        bins = bins,
        inherit.aes = FALSE,
        ...
    )
}


#' @rdname geom_tscontour
#' @export
geom_tsheatmap <- function(trait, resolution = 0.001, bins = 24, ...) {
    .Deprecated("geom_tscontour")
    geom_tscontour(trait = trait, resolution = resolution, bins = bins, ...)
}


#' Add a filled 2D density layer of points in treespace
#'
#' A thin wrapper around `ggplot2::geom_density_2d_filled()` for showing
#' the density of tips (or other points) in morphospace.
#'
#' @param mapping aesthetic mapping, passed to `geom_density_2d_filled()`
#' @param data data to use for this layer; defaults to the plot data
#' @param bins number of density contour bins
#' @param ... additional parameters for `geom_density_2d_filled()`
#'
#' @return A standard ggplot2 layer from `geom_density_2d_filled()`.
#' @examples
#' library(ggtree)
#' library(phytools)
#' library(ggtreeSpace)
#'
#' tr <- rtree(30)
#' td <- fastBM(tr, nsim = 2)
#' ggtreespace(tr, td) +
#'     geom_tsdensity() +
#'     geom_tippoint()
#' @export
#' @importFrom ggplot2 geom_density_2d_filled
geom_tsdensity <- function(mapping = NULL, data = NULL, ..., bins = 24) {
    ggplot2::geom_density_2d_filled(
        mapping = mapping,
        data = data,
        bins = bins,
        ...
    )
}


#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom dplyr left_join
#' @importFrom tidyselect all_of
#' @importFrom tibble rownames_to_column
#' @importFrom tidyr pivot_longer
#' @importFrom interp interp
make_hm_data <- function(data, trait, resolution) {
    if (is.null(trait)) {
        stop("Trait data is required.", call. = FALSE)
    }
    if (!is.numeric(resolution) || length(resolution) != 1L ||
        !is.finite(resolution) || resolution <= 0) {
        stop("`resolution` must be a single positive number.", call. = FALSE)
    }

    absent <- setdiff(c("node", "x", "y"), names(data))
    if (length(absent) > 0L) {
        stop("Plot data must contain column(s): ",
             paste(absent, collapse = ", "), ".", call. = FALSE)
    }

    # 临时列名承接 trait 值，避免与 plot data 已有列（x/y/label/...）冲突
    value_col <- ".tscontour_value"
    while (value_col %in% names(data)) {
        value_col <- paste0(value_col, "_")
    }

    if (is.data.frame(trait)) {
        if (!"node" %in% names(trait)) {
            stop("Trait data should contain a `node` column with corresponding node numbers.",
                 call. = FALSE)
        }
        trait_cols <- setdiff(names(trait), "node")
        if (length(trait_cols) == 0L) {
            stop("Trait data should contain at least one trait column besides `node`.",
                 call. = FALSE)
        }
        if (length(trait_cols) > 1L) {
            warning("Only the first trait column will be used.", call. = FALSE)
        }
        trait_col <- trait_cols[1L]
        traitd <- trait[, c("node", trait_col), drop = FALSE]
        names(traitd)[names(traitd) == trait_col] <- value_col

        dt <- left_join(data, traitd, by = "node")
        s <- dt[, c("x", "y", value_col), drop = FALSE]
        names(s) <- c("x", "y", "z")
    } else if (is.character(trait)) {
        if (length(trait) != 1L || is.na(trait)) {
            stop("`trait` must be a single column name.", call. = FALSE)
        }
        if (!trait %in% names(data)) {
            stop("Plot data do not contain this trait: ", trait, ".", call. = FALSE)
        }
        s <- data |>
            select(x = all_of("x"), y = all_of("y"), z = all_of(trait))
    } else {
        stop("Trait input should be either a data frame with node numbers and a trait column, or a trait name present in the plot data.",
             call. = FALSE)
    }

    # 只在 x/y/z 上过滤：不要 na.omit() 整棵树的数据框
    # （内部节点 label 常为 NA，整行丢弃会静默丢掉内部节点的 trait 值）
    s <- s |>
        filter(!is.na(.data$x), !is.na(.data$y), !is.na(.data$z))

    if (!is.numeric(s$z)) {
        stop("Trait values must be numeric.", call. = FALSE)
    }
    if (nrow(s) < 3L) {
        stop("At least 3 non-missing trait points are required for interpolation; got ",
             nrow(s), ".", call. = FALSE)
    }
    if (length(unique(s$x)) < 2L || length(unique(s$y)) < 2L) {
        stop("Trait coordinates are degenerate: at least two distinct x and two distinct y values are required.",
             call. = FALSE)
    }
    if (anyDuplicated(s[, c("x", "y"), drop = FALSE])) {
        stop("Duplicated (x, y) coordinates are not supported by interpolation.",
             call. = FALSE)
    }

    xo <- seq(min(s$x), max(s$x), by = resolution)
    yo <- seq(min(s$y), max(s$y), by = resolution)
    nx <- length(xo)
    ny <- length(yo)
    if (nx < 2L || ny < 2L) {
        stop("Interpolation grid has fewer than 2 points along x or y (nx = ",
             nx, ", ny = ", ny, "); use a smaller `resolution`.", call. = FALSE)
    }
    if (as.numeric(nx) * as.numeric(ny) > 1e6) {
        stop("The interpolation grid (", nx, " x ", ny, " = ",
             format(as.numeric(nx) * as.numeric(ny), scientific = FALSE),
             " points) is too large; increase `resolution`.", call. = FALSE)
    }

    coords <- interp(
        x = s$x,
        y = s$y,
        z = s$z,
        xo = xo,
        yo = yo
    )

    dz <- as.data.frame(coords$z)
    rownames(dz) <- coords$x
    colnames(dz) <- coords$y
    dz <- rownames_to_column(dz, var = "x")
    df <- dz |>
        pivot_longer(-1, names_to = "y", values_to = "z")
    df$x <- as.double(df$x)
    df$y <- as.double(df$y)

    df
}
