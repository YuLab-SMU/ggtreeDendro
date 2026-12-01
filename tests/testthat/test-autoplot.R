library(ggtree)
library(ggtreeDendro)

data(USArrests)
d <- dist(USArrests)
hc <- hclust(d, 'ave')

test_that('autoplot supports hclust and dendrogram', {
    expect_s3_class(autoplot(hc), 'ggtree')
    expect_s3_class(autoplot(as.dendrogram(hc)), 'ggtree')
})

test_that('autoplot methods for S3 list-based objects work', {
    hdb <- structure(list(hc = hc), class = 'hdbscan')
    expect_s3_class(autoplot(hdb), 'ggtree')

    hkm <- structure(list(hclust = hc), class = 'hkmeans')
    expect_s3_class(autoplot(hkm), 'ggtree')

    bc <- structure(list(hclust = hc), class = 'bclust')
    expect_s3_class(autoplot(bc), 'ggtree')
})

test_that('autoplot supports ggdendro dendro objects', {
    skip_if_not_installed('ggdendro')
    dd <- ggdendro::dendro_data(hc)
    expect_s3_class(autoplot(dd), 'ggtree')
})

test_that('geom_line_cutree draws the line at the cut height', {
    xint <- function(p) {
        bd <- ggplot2::ggplot_build(p)$data
        vi <- bd[vapply(bd, function(x) 'xintercept' %in% names(x), logical(1))]
        as.numeric(unique(vi[[1]]$xintercept)[1])
    }
    p2 <- autoplot(hc) + geom_line_cutree(4)
    ref <- autoplot(hc) +
        ggplot2::geom_vline(xintercept = -hc$height[length(hc$order) - 4])
    expect_equal(xint(p2), xint(ref))
})

test_that('geom_line_cutree ignores a cut with one group per leaf', {
    p <- autoplot(hc)
    expect_equal(length((p + geom_line_cutree(length(hc$order)))$layers),
                 length(p$layers))
})

test_that('geom_rect_subtree and scale_color_subtree work', {
    expect_s3_class(autoplot(hc) + geom_rect_subtree(4), 'ggtree')
    expect_s3_class(autoplot(hc) + scale_color_subtree(3), 'ggtree')
})

test_that('group must be a named vector', {
    expect_error(autoplot(hc) + geom_rect_subtree(), 'named vector')
    expect_error(autoplot(hc) + scale_color_subtree(factor(rep(1:2, 25))),
                 'named vector')
})

test_that('geom_rect_subtree restores global options', {
    old <- options(clade_align = 'USER_SET', clade_width_extend = 999)
    on.exit(options(old), add = TRUE)
    invisible(autoplot(hc) + geom_rect_subtree(4))
    expect_equal(getOption('clade_align'), 'USER_SET')
    expect_equal(getOption('clade_width_extend'), 999)
})
