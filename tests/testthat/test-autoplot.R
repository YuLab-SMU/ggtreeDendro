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
    expect_true(all(c('rpart_node', 'split', 'split_label', 'prediction', 'n', 'deviance') %in%
                    names(p$data)))
    expect_true(any(p$data$split != '<leaf>'))
    expect_true(any(grepl('<|>=|>', p$data$label[!p$data$isTip])))
    expect_true(all(grepl('n=', p$data$label[p$data$isTip])))
    # classification tips carry the class name, not the numeric code
    expect_true(all(p$data$label[p$data$isTip] %in%
                    paste0(levels(iris$Species), ' (n=', p$data$n[p$data$isTip], ')')))
    lab_layers <- vapply(p$layers, function(x) class(x$geom)[1], character(1))
    expect_gte(sum(grepl('GGtree', lab_layers)), 2)
    expect_silent(ggplot2::ggplot_build(p))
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

test_that('autoplot supports partykit constparty trees', {
    skip_if_not_installed('partykit')
    fit <- partykit::ctree(Species ~ ., data = iris)
    p <- autoplot(fit)
    expect_s3_class(p, 'ggtree')
    expect_true(all(c('party_node', 'split', 'split_label', 'prediction', 'n') %in% names(p$data)))
    expect_true(any(p$data$split != '<leaf>'))
    expect_true(any(grepl('<=|>|[|]', p$data$label[!p$data$isTip])))
    expect_true(all(grepl('n=', p$data$label[p$data$isTip])))
    lab_layers <- vapply(p$layers, function(x) class(x$geom)[1], character(1))
    expect_gte(sum(grepl('GGtree', lab_layers)), 2)
    expect_silent(ggplot2::ggplot_build(p))
})

test_that('autoplot supports partykit modelparty trees', {
    skip_if_not_installed('partykit')
    fit <- partykit::glmtree(am ~ wt + hp, data = mtcars, family = binomial)
    p <- autoplot(fit)
    expect_s3_class(p, 'ggtree')
    expect_true(is.numeric(p$data$prediction))

    stump <- partykit::ctree(Species ~ 1, data = iris)
    expect_error(autoplot(stump), 'no splits')

    lfit <- partykit::lmtree(Sepal.Length ~ Petal.Length | Species + Petal.Width,
                             data = iris)
    lp <- autoplot(lfit)
    expect_true(is.character(lp$data$prediction[lp$data$isTip]))
    expect_true(all(grepl('\\.\\.', lp$data$prediction[lp$data$isTip])))
})

test_that('autoplot.party uses leaf prediction ranges for modelparty', {
    skip_if_not_installed('partykit')
    fit <- partykit::lmtree(Sepal.Length ~ Petal.Length | Species + Petal.Width,
                            data = iris)
    p <- autoplot(fit)
    tips <- p$data[p$data$isTip, ]
    expect_true(all(grepl('\\.\\.\\d', tips$label)))
    expect_false(any(grepl('^4\\.9455', tips$label)))
})

test_that('decision-tree split labels are unified and factor-aware', {
    skip_if_not_installed('rpart')
    skip_if_not_installed('partykit')
    internal <- function(p) p$data$label[!p$data$isTip]
    rule <- '^[^:]+: .+ [|] .+$'

    fr <- rpart::rpart(Species ~ ., data = iris,
                       control = rpart::rpart.control(cp = 0.2))
    lab <- internal(autoplot(fr))
    expect_true(all(grepl(rule, lab)))
    expect_true(any(grepl('Petal.Length', lab)))

    fp <- partykit::ctree(Species ~ ., data = iris)
    expect_true(all(grepl(rule, internal(autoplot(fp)))))

    set.seed(1)
    df <- data.frame(y = factor(rep(c('a', 'b'), each = 20)),
                     x = factor(rep(c('p', 'q', 'r', 's'), each = 10)))
    ff <- rpart::rpart(y ~ x, data = df,
                       control = rpart::rpart.control(cp = 0.001, minsplit = 2))
    lab <- internal(autoplot(ff))
    expect_true(all(grepl(rule, lab)))
    expect_true(any(grepl('p,q', lab, fixed = TRUE)))
    expect_false(any(grepl('=ab', lab, fixed = TRUE)))

    set.seed(42)
    dp <- data.frame(y = factor(sample(c('a', 'b', 'c'), 120, TRUE)),
                     grp = factor(sample(c('low', 'mid', 'high'), 120, TRUE)))
    fm <- partykit::ctree(
        y ~ grp, data = dp,
        control = partykit::ctree_control(mincriterion = 0.001,
                                          minsplit = 2, minbucket = 1)
    )
    lab <- internal(autoplot(fm))
    expect_true(all(grepl(rule, lab)))
    expect_true(any(grepl('grp', lab)))
})

test_that('long internal decision-tree labels use fixed smaller text size', {
    p <- autoplot(rpart::rpart(Species ~ ., data = iris,
                               control = rpart::rpart.control(cp = 0.2)))
    p$data$label[!p$data$isTip] <- c(
        'short: < 1 | >= 1',
        'very.long.variable.name: low, medium | high'
    )
    p2 <- ggtreeDendro:::.add_decision_tree_labels(p)
    bd <- ggplot2::ggplot_build(p2)$data
    text_layers <- bd[vapply(bd, function(x) 'label' %in% names(x), logical(1))]
    txt <- do.call(rbind, text_layers)
    s_short <- txt$size[txt$label == 'short: < 1 | >= 1'][1]
    s_long <- txt$size[txt$label == 'very.long.variable.name: low, medium | high'][1]
    expect_gt(s_short, s_long)
})

test_that('decision trees keep the coordinate system of a radial layout', {
    skip_if_not_installed('partykit')
    fit <- partykit::ctree(Species ~ ., data = iris)

    expect_s3_class(autoplot(fit)$coordinates, 'CoordCartesian')
    expect_s3_class(autoplot(fit, layout = 'circular')$coordinates, 'CoordPolar')
    expect_s3_class(autoplot(fit, layout = 'fan')$coordinates, 'CoordPolar')

    circ <- autoplot(fit, layout = 'circular')
    expect_silent(ggplot2::ggplot_build(circ))
})

test_that('autoplot decision trees can skip the default labels', {
    skip_if_not_installed('rpart')
    fit <- rpart::rpart(Species ~ ., data = iris,
                        control = rpart::rpart.control(cp = 0.2))
    bare <- autoplot(fit, labels = FALSE)
    expect_s3_class(bare, 'ggtree')

    labelled <- autoplot(fit)
    expect_lt(length(bare$layers), length(labelled$layers))
    expect_false(any(vapply(labelled$layers,
                            function(x) grepl('TextGGtree', class(x$geom)[1]),
                            logical(1))[
        seq_along(bare$layers)]))
})

test_that('rpart sample counts match the fitted frame', {
    skip_if_not_installed('rpart')
    fit <- rpart::rpart(mpg ~ wt + hp + disp, data = mtcars,
                        control = rpart::rpart.control(cp = 0.001, minsplit = 2))
    p <- autoplot(fit)
    node_id <- as.integer(rownames(fit$frame))
    expect_equal(p$data$n[match(node_id, p$data$rpart_node)], fit$frame$n)
})

test_that('survival responses are detected and labelled without a prediction', {
    skip_if_not_installed('survival')
    surv <- survival::Surv(c(1, 2, 3), c(0, 1, 1))
    expect_true(ggtreeDendro:::.has_surv_response(list(time = 1:3, status = surv)))
    expect_false(ggtreeDendro:::.has_surv_response(list(x = 1:3)))

    lab <- ggtreeDendro:::.party_tip_label(c(NA, 4.95, '1.0..2.0'), c(3, 4, 5))
    expect_equal(lab, c('n=3', '4.95 (n=4)', '1.0..2.0 (n=5)'))
})
