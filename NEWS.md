# ggtreeDendro 1.17.1.009
+ label `rpart` classification tips with the class name instead of the numeric class code (2026-12-07, Mon)
+ size the right margin of a decision tree from its longest tip label, so long labels are no longer cut off, and keep that margin when `labels = FALSE` (2026-12-07, Mon)
+ add a decision-tree section to the vignette comparing the native `rpart` plot with `autoplot()` and showing ggtree layers on the same tree (2026-12-07, Mon)
+ keep radial layouts radial: the rectangular-only label extras (extra right margin, clipping off, nudges) are no longer applied to `layout = "circular"`, `"fan"` and other polar layouts (2026-12-07, Mon)
+ hide the tip prediction for `Surv` responses, which have no single response value to print (2026-12-07, Mon)
+ use the exported `partykit::character_split()` with a fallback instead of `partykit:::` internals (2026-12-07, Mon)
+ add `labels = FALSE` to `autoplot.rpart()` and `autoplot.party()`, and drop the duplicated tip-label layer from the examples (2026-12-07, Mon)
+ document that the `prediction` column is numeric, a factor, or a `min..max` string depending on the model class (2026-12-07, Mon)
+ fix `autoplot.party()` tip labels for `modelparty` objects by reporting per-leaf prediction ranges (not a single first fitted value), and make long/short internal rule-label sizes use fixed values so they are not rescaled by ggplot2 continuous size mapping (2026-12-04, Fri)
+ polish decision-tree rule labels by normalizing comparison spacing across `rpart` and `partykit` so the default display uses a more consistent `var: branch1 | branch2` format, and shrink long internal labels slightly to reduce crowding (2026-12-03, Thu)
+ improve the default decision-tree layout: internal split rules get better placement, tip labels get extra right margin, and the default tree is no longer clipped at the tips (2026-12-03, Thu)

# ggtreeDendro 1.17.1.005
+ unify decision-tree split labels as `var: branch1 | branch2`, expand factor/multiway splits with real level names, and fix rpart labels to describe each internal node's own split rather than its incoming edge (2026-12-03, Thu)
+ make `autoplot.rpart()` and `autoplot.party()` display decision-tree labels by default: split rules on internal nodes and prediction/sample-count labels on tips (2026-12-03, Thu)
+ add `autoplot.party()` for `partykit` trees, including `constparty` and `modelparty`, with split-variable labels and prediction/sample-count tip labels (2026-12-03, Thu)
+ add `autoplot.rpart()` to plot fitted rpart decision trees as ggtree objects, with split-variable labels and prediction/sample-count tip labels (2026-12-02, Wed)
+ unify group parsing in the three subtree layers with an internal normalizer: k, cutree() results, kmeans objects and named clustering vectors all work, and unnamed vectors now fail with a clear message (2026-12-02, Wed)

# ggtreeDendro 1.17.1

+ geom layers use `as.phylo(plot)` instead of `as.phylo(plot$data)` and drop the `/2` height compensation, now that treeio translates hclust branch lengths (2026-12-01, Tue)
+ fix `autoplot()` methods for `hdbscan`, `hkmeans` and `dendro` objects that failed with `@` or coercion errors (2026-12-01, Tue)
+ skip `geom_line_cutree()` when a cut produces one group per leaf (2026-12-01, Tue)
+ fix `geom_rect_subtree()` and `autoplot.pvclust()` overwriting global options; handle empty `pvrect` results (2026-12-01, Tue)
+ replace deprecated `aes_()` and fix `R CMD check` warnings for S3 method signatures and undocumented `hctype` (2026-12-01, Tue)
+ add tests for `autoplot` methods and geom layers (2026-12-01, Tue)

# ggtreeDendro 1.16.0

+ Bioconductor RELEASE_3_24 (2026-11-25, Wed)

# ggtreeDendro 1.14.0

+ Bioconductor RELEASE_3_23 (2026-04-29, Wed)

# ggtreeDendro 1.12.0

+ Bioconductor RELEASE_3_22 (2025-11-01, Sat)

# ggtreeDendro 1.10.0

+ Bioconductor RELEASE_3_21 (2025-04-17, Thu)

# ggtreeDendro 1.8.0

+ Bioconductor RELEASE_3_20 (2024-10-30, Wed)

# ggtreeDendro 1.6.0

+ Bioconductor RELEASE_3_19 (2024-05-15, Wed)

# ggtreeDendro 1.4.0

+ Bioconductor RELEASE_3_18 (2023-10-25, Wed)

# ggtreeDendro 1.3.2

+ update according to the change of tidytree (2023-08-18, Fri)

# ggtreeDendro 1.3.1

+ `autoplot` method for 'dendro' object (`ggdendro::dendro_data()` output) (2023-03-02, Thu)    
    - see also <https://github.com/YuLab-SMU/treeio/pull/95>

# ggtreeDendro 1.2.0

+ Bioconductor RELEASE_3_17 (2023-05-03, Wed)

# ggtreeDendro 1.1.3

+ `autoplot` method for 'genoMatriXeR' and 'multiLocalZScore' objects (both defined in the 'regioneReloaded' package) (2023-02-11, Sat)
+ `autoplot` method for 'ClusterExperiment' object (2022-11-28, Mon)

# ggtreeDendro 1.1.2

+ `plot_wgcna()` for visualizing WGCNA dendrogram (2022-11-06, Sun)
+ supports `hkmeans` object defined in the `factoextra` package (2022-11-06, Sun)
+ set default `options` to align `geom_rect_subtree()` and adjust width extension.

# ggtreeDendro 1.1.1

+ `geom_rect_subtree` layer to hilight subtrees (2022-11-03, Thu)
+ supports `bclust` object (S3) output by `e1071::bclust()` 
+ supports `hdbscan` object 

# ggtreeDendro 1.0.0

+ Bioconductor RELEASE_3_16 (2022-11-02, Wed)

## ggtreeDendro 0.99.11

+ `autoplot` method for `bclust` object (S4) (2022-10-08, Sat)
+ `scale_color_subtree` from `ggtree` package (2022-09-23, Fri)
+ `geom_line_cutree` to add a line at the position where the tree was cut by `cutree()` 
+ solve issues requested by Bioconductor review (2022-09-21, Wed)
    - <https://github.com/Bioconductor/Contributions/issues/2748#issuecomment-1249521341>
+ add paramters `label_edge` and `alpha` in `autoplot.pvclust` (2022-08-18, Thu)
+ add examples of `pvclust` in vignettes (2022-08-17, Wed)
+ `autoplot()` method for `pvclust` object (2022-08-15, Mon)
+ fixed `BiocCheck()` (2022-08-12, Fri)
+ add `biocViews` in DESCRIPTION (2022-08-12, Fri)
+ `autoplot()` methods for `linkage`, `hclust`, `dendrogram`, `agnes`, `diana` and `twins` objects (2022-08-12, Fri)
