#' Convert an rpart fit to a phylo tree
#'
#' @noRd
.rpart_phylo <- function(object) {
    frame <- object$frame
    node_id <- as.integer(rownames(frame))
    if (is.null(frame) || !nrow(frame) || anyNA(node_id) ||
        anyDuplicated(node_id) || node_id[1L] != 1L) {
        stop("Invalid rpart object: expected a frame with root node 1.", call. = FALSE)
    }

    is_leaf <- frame$var == "<leaf>"
    leaf_rows <- which(is_leaf)
    split_rows <- which(!is_leaf)
    if (!length(split_rows)) {
        stop("Cannot plot an rpart tree with no splits.", call. = FALSE)
    }
    n_tip <- length(leaf_rows)
    phylo_node <- integer(nrow(frame))
    phylo_node[leaf_rows] <- seq_len(n_tip)
    phylo_node[split_rows] <- n_tip + seq_along(split_rows)

    parent_rows <- match(node_id[-1L] %/% 2L, node_id)
    if (anyNA(parent_rows)) {
        stop("Invalid rpart object: a node has no parent in the frame.", call. = FALSE)
    }
    edge <- cbind(phylo_node[parent_rows], phylo_node[-1L])

    prediction <- frame$yval
    if (!is.null(object$ylevels)) {
        prediction <- object$ylevels[as.integer(frame$yval)]
    }
    tip_label <- paste0(as.character(prediction[leaf_rows]),
                        " (n=", frame$n[leaf_rows], ")")
    tree <- structure(
        list(
            edge = edge,
            edge.length = rep(1, nrow(edge)),
            tip.label = tip_label,
            Nnode = length(split_rows),
            node.label = frame$var[split_rows]
        ),
        class = "phylo"
    )
    list(tree = tree, frame = frame, node_id = node_id,
         phylo_node = phylo_node, prediction = prediction)
}

#' Plot an rpart decision tree with ggtree
#'
#' Internal-node labels show the splitting variable. Tip labels show the
#' predicted response and sample count; the returned plot data also includes
#' the original rpart node id, sample count, deviance and prediction.
#'
#' @rdname autoplot.rpart
#' @param object an object of class `rpart`
#' @param layout layout passed to [ggtree::ggtree()]
#' @param ... additional arguments passed to [ggtree::ggtree()]
#' @return a ggtree object
#' @method autoplot rpart
#' @export
#' @examples
#' if (requireNamespace("rpart", quietly = TRUE)) {
#'   fit <- rpart::rpart(Species ~ ., data = iris,
#'                       control = rpart::rpart.control(cp = 0.2))
#'   autoplot(fit) + ggtree::geom_tiplab()
#' }
autoplot.rpart <- function(object, layout = "rectangular", ...) {
    converted <- .rpart_phylo(object)
    p <- ggtree::ggtree(converted$tree, layout = layout, ...)
    i <- match(p$data$node, converted$phylo_node)
    p$data$rpart_node <- converted$node_id[i]
    p$data$split <- converted$frame$var[i]
    p$data$prediction <- converted$prediction[i]
    p$data$n <- converted$frame$n[i]
    p$data$deviance <- converted$frame$dev[i]
    p
}
