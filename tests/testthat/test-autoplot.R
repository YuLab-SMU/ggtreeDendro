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

test_that('all three layers accept the same group inputs', {
    grp <- cutree(hc, 4)
    named_factor <- setNames(factor(rep(1:4, length.out = length(hc$labels))),
                            hc$labels)
    km <- kmeans(scale(USArrests), 4)
    for (g in list(4, grp, named_factor, km)) {
        expect_s3_class(autoplot(hc) + geom_line_cutree(g), 'ggtree')
        expect_s3_class(autoplot(hc) + geom_rect_subtree(g), 'ggtree')
        expect_s3_class(autoplot(hc) + scale_color_subtree(g), 'ggtree')
    }
})

test_that('group must be a named vector in every layer', {
    bad <- factor(rep(1:2, 25))
    expect_error(autoplot(hc) + geom_line_cutree(bad), 'named vector')
    expect_error(autoplot(hc) + geom_rect_subtree(bad), 'named vector')
    expect_error(autoplot(hc) + scale_color_subtree(bad), 'named vector')
    expect_error(autoplot(hc) + geom_rect_subtree(), 'named vector')
})

test_that('geom_rect_subtree restores global options', {
    old <- options(clade_align = 'USER_SET', clade_width_extend = 999)
    on.exit(options(old), add = TRUE)
    invisible(autoplot(hc) + geom_rect_subtree(4))
    expect_equal(getOption('clade_align'), 'USER_SET')
    expect_equal(getOption('clade_width_extend'), 999)
})

test_that('autoplot supports rpart classification trees', {
    skip_if_not_installed('rpart')
    fit <- rpart::rpart(Species ~ ., data = iris,
                        control = rpart::rpart.control(cp = 0.2))
    p <- autoplot(fit)
    expect_s3_class(p, 'ggtree')
    expect_true(all(c('rpart_node', 'split', 'prediction', 'n', 'deviance') %in%
                    names(p$data)))
    expect_true(any(p$data$split != '<leaf>'))
    expect_true(all(grepl('n=', p$data$label[p$data$isTip])))
    expect_silent(ggplot2::ggplot_build(p + ggtree::geom_tiplab()))
})

test_that('autoplot supports an rpart regression tree', {
    skip_if_not_installed('rpart')
    fit <- rpart::rpart(mpg ~ wt + hp, data = mtcars,
                        control = rpart::rpart.control(cp = 0.1))
    p <- autoplot(fit)
    expect_s3_class(p, 'ggtree')
    expect_true(is.numeric(p$data$prediction))

    stump <- rpart::rpart(mpg ~ wt, data = mtcars,
                          control = rpart::rpart.control(cp = 1))
    expect_error(autoplot(stump), 'no splits')
})
