#' Format decision-tree split labels for display
#'
#' @noRd
.format_decision_tree_rule <- function(x) {
    x <- gsub('<=\\s*', '__LE__', x)
    x <- gsub('>=\\s*', '__GE__', x)
    x <- gsub('<\\s*', '< ', x)
    x <- gsub('>\\s*', '> ', x)
    x <- gsub('__LE__', '<= ', x, fixed = TRUE)
    x <- gsub('__GE__', '>= ', x, fixed = TRUE)
    x <- gsub('\\s+', ' ', x)
    trimws(x)
}

#' Give a decision tree the right margin for tip labels
#'
#' @importFrom ggtree xlim_tree
#' @noRd
.add_decision_tree_layout <- function(p, layout = "rectangular") {
    # Radial layouts keep their own coordinate system; only rectangular trees
    # need the extra right margin that stops tip labels being clipped.
    rectangular <- is.character(layout) &&
        layout %in% c("rectangular", "dendrogram", "slanted", "roundrect")
    if (!rectangular) {
        return(p)
    }
    tip_chr <- as.character(p$data$label[p$data$isTip])
    n_chr <- suppressWarnings(max(nchar(tip_chr), na.rm = TRUE))
    if (!is.finite(n_chr)) {
        n_chr <- 0
    }
    p +
        ggtree::xlim_tree(0.5) +
        ggplot2::coord_cartesian(clip = "off") +
        ggplot2::theme(
            plot.margin = ggplot2::margin(6, 6 + 5.5 * n_chr, 6, 6, unit = "pt")
        )
}

#' Add default labels for a decision tree plot
#'
#' @noRd
.add_decision_tree_labels <- function(p, layout = "rectangular") {
    rectangular <- is.character(layout) &&
        layout %in% c("rectangular", "dendrogram", "slanted", "roundrect")
    nudge_x <- if (rectangular) 0.02 else 0
    nudge_y <- if (rectangular) 0.2 else 0

    p <- .add_decision_tree_layout(p, layout)

    p +
        ggtree::geom_nodelab(
            ggplot2::aes(label = .data$label,
                         subset = !.data$isTip & nchar(.data$label) <= 20),
            hjust = 0,
            nudge_x = nudge_x,
            nudge_y = nudge_y,
            size = 3
        ) +
        ggtree::geom_nodelab(
            ggplot2::aes(label = .data$label,
                         subset = !.data$isTip & nchar(.data$label) > 20),
            hjust = 0,
            nudge_x = nudge_x,
            nudge_y = nudge_y,
            size = 2.6
        ) +
        ggtree::geom_tiplab(align = rectangular,
                            linetype = NA,
                            offset = if (rectangular) 0.08 else 0)
}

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
    ylevels <- attr(object, 'ylevels')
    if (!is.null(ylevels)) {
        prediction <- ylevels[as.integer(frame$yval)]
    }
    tip_label <- paste0(as.character(prediction[leaf_rows]),
                        " (n=", frame$n[leaf_rows], ")")
    split_label <- rep("<leaf>", nrow(frame))
    lab <- labels(object, collapse = FALSE, minlength = 0L)
    split_label[split_rows] <- .format_decision_tree_rule(paste0(
        as.character(frame$var[split_rows]), ": ",
        lab[split_rows, 1L], " | ", lab[split_rows, 2L]
    ))
    tree <- structure(
        list(
            edge = edge,
            edge.length = rep(1, nrow(edge)),
            tip.label = tip_label,
            Nnode = length(split_rows),
            node.label = split_label[split_rows]
        ),
        class = "phylo"
    )
    list(tree = tree, frame = frame, node_id = node_id,
         phylo_node = phylo_node, prediction = prediction,
         split_label = split_label)
}

#' Plot an rpart decision tree with ggtree
#'
#' Internal-node labels show the split rule. Tip labels show the predicted
#' response and sample count by default; the returned plot data also includes
#' the original rpart node id, split rule, sample count, deviance and
#' prediction.
#'
#' @rdname autoplot.rpart
#' @param object an object of class `rpart`
#' @param layout layout passed to [ggtree::ggtree()]
#' @param labels logical whether to add the default split-rule and tip-label
#' layers, default is TRUE. Set to FALSE to get a bare tree.
#' @param ... additional arguments passed to [ggtree::ggtree()]
#' @return a ggtree object
#' @method autoplot rpart
#' @export
#' @examples
#' if (requireNamespace("rpart", quietly = TRUE)) {
#'   fit <- rpart::rpart(Species ~ ., data = iris,
#'                       control = rpart::rpart.control(cp = 0.2))
#'   autoplot(fit)
#' }
autoplot.rpart <- function(object, layout = "rectangular", labels = TRUE, ...) {
    converted <- .rpart_phylo(object)
    p <- ggtree::ggtree(converted$tree, layout = layout, ...)
    i <- match(p$data$node, converted$phylo_node)
    p$data$rpart_node <- converted$node_id[i]
    p$data$split <- converted$frame$var[i]
    p$data$split_label <- converted$split_label[i]
    p$data$prediction <- converted$prediction[i]
    p$data$n <- converted$frame$n[i]
    p$data$deviance <- converted$frame$dev[i]
    if (!labels) {
        return(.add_decision_tree_layout(p, layout))
    }
    .add_decision_tree_labels(p, layout)
}
