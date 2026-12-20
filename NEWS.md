# ggtreeSpace 1.11.0.003

+ `ggtreespace()` and `geom_treespace()` accept `tidydr::dr()` `DrResult` objects, using their first two dimensions; axis labels use the recorded method and eigenvalue semantics (2026-12-20, Sun)
+ rename `geom_tsheatmap()` to `geom_tscontour()` (deprecated alias kept) and add `geom_tsdensity()` (2026-12-20, Sun)
+ `ggtreespace()` accepts `prcomp`/`princomp` projections and gains `ci = TRUE` for ancestral-state confidence intervals (2026-12-20, Sun)
+ `phylospm()` gains `diag`, `upper`, `lower`, `mapping`, `facet`, `cor.method` and `bins` options (2026-12-20, Sun)
+ add ggiraph interactive support through ggtree; move the full tutorial into the treedata book and keep a short package vignette pointing to it (2026-12-20, Sun)

+ `ggtreespace()` now follows the standard `ggtree()` pipeline and returns a genuine `ggtree` object; trait coordinates are stored in the tree data's `x`/`y` columns before plotting (2026-12-20, Sun)
+ fix trait row alignment and ancestor reconstruction; `geom_treespace()` returns a standard `geom_tree()` layer; remove helper exports `make_ts_data()` and `layout_treespace()` (2026-12-20, Sun)
+ `geom_tsheatmap()` returns a standard ggplot2 layer with build-time data and input validation (2026-12-18, Fri)
+ fix `phylospm()` trait alignment, tip labels and returned `ggmatrix` class (2026-12-18, Fri)

# ggtreeSpace 1.10.0

+ Bioconductor RELEASE_3_24 (2026-11-25, Wed)

# ggtreeSpace 1.8.0

+ Bioconductor RELEASE_3_23 (2026-04-29, Wed)

# ggtreeSpace 1.6.0

+ Bioconductor RELEASE_3_22 (2025-11-01, Sat)

# ggtreeSpace 1.5.1

+ fixed R check (2025-07-24, Thu)

# ggtreeSpace 1.4.0

+ Bioconductor RELEASE_3_21 (2025-04-17, Thu)

# ggtreeSpace 1.2.0

+ Bioconductor RELEASE_3_20 (2024-10-30, Wed)

# ggtreeSpace 1.1.1

+ update `geom_treespace()` (2024-09-07)

# ggtreeSpace 1.0.0

+ Bioconductor RELEASE_3_19 (2024-05-15, Wed)

# 0.99.4

+ address BioC review comments (2024-04-09, Tue, #7-#10)
+ add vignette (2024-03-23, Sat)
+ fixed issues reported by BiocCheck (2024-03-21, Thu)
+ `phylospm()` (2022-11-22)
+ `geom_tsheatmap()` (2022-11-18)
+ `geom_treeSpace()` & `ggphylospm()` (2022-11-15)
+ `ggtreeSpace()` to plot phylomorphospace (2022-06-25)
