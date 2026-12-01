##' scale tree color by subtree (e.g., output of cutree, kmeans, or other clustering algorithm)
##'
##' 
##' @title scale_color_subtree
##' @rdname scale-color-subtree
##' @param group taxa group information
##' @return updated tree view
##' @export
##' @examples
##' d <- dist(USArrests)
##' hc <- hclust(d, "ave")
##' autoplot(hc) + scale_color_subtree(3)
##' @author Guangchuang Yu
scale_color_subtree <- function(group) {
    if (inherits(group, 'kmeans')) {
        group <- group$cluster
    } 

    structure(group,
              class = 'color_subtree'
              )
}

##' @rdname scale-color-subtree
##' @importFrom stats as.hclust
##' @importFrom ggtree groupOTU
##' @export
scale_colour_subtree <- scale_color_subtree

scale_color_subtree_ <- function(p, group) {
    group <- hc_cluster(as.hclust(as.phylo(p$data)), group)
    if (is.null(names(group)))
        stop("'group' must be a named vector (e.g. cutree() output)", call. = FALSE)

    g <- split(names(group), group)
    groupOTU(p, g, group_name = 'subtree') +
        aes(color = .data$subtree)
}


##' @method ggplot_add color_subtree
##' @export
ggplot_add.color_subtree <- function(object, plot, ...) {
    scale_color_subtree_(plot, object)
}

