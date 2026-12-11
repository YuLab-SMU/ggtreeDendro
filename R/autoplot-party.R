#' Collect topology from a partykit partynode
#'
#' @noRd
.collect_party_nodes <- function(node, parent = NA_integer_, state) {
    raw <- unclass(node)
    is_leaf <- is.null(raw$kids) || !length(raw$kids)
    state$rows[[length(state$rows) + 1L]] <- data.frame(
        id = raw$id,
        parent = parent,
        split_varid = if (is.null(raw$split)) NA_integer_ else raw$split$varid,
        is_leaf = is_leaf
    )

    if (is_leaf) {
        state$leaf_order <- c(state$leaf_order, raw$id)
        state$desc[[as.character(raw$id)]] <- raw$id
        return(raw$id)
    }

    state$split_order <- c(state$split_order, raw$id)
    desc <- unlist(lapply(raw$kids, .collect_party_nodes,
                          parent = raw$id, state = state),
                   use.names = FALSE)
    state$desc[[as.character(raw$id)]] <- desc
    desc
}

#' Build a typed prediction vector for partykit nodes
#'
#' @noRd
.party_prediction_vector <- function(template, n) {
    if (is.factor(template)) {
        factor(rep(NA_character_, n), levels = levels(template))
    } else if (is.numeric(template)) {
        rep(NA_real_, n)
    } else if (is.logical(template)) {
        rep(NA, n)
    } else {
        rep(NA_character_, n)
    }
}

#' Does the party data carry a survival response?
#'
#' @noRd
.has_surv_response <- function(data) {
    any(vapply(data, function(x) inherits(x, 'Surv'), logical(1)))
}

#' Format a decision-tree tip label from prediction and sample count
#'
#' @noRd
.party_tip_label <- function(prediction, n) {
    pred_chr <- as.character(prediction)
    ifelse(is.na(pred_chr),
           paste0('n=', n),
           paste0(pred_chr, ' (n=', n, ')'))
}

#' Convert a partykit tree to a phylo tree
#'
#' @importFrom stats setNames
#' @noRd
.party_phylo <- function(object) {
    state <- new.env(parent = emptyenv())
    state$rows <- list()
    state$leaf_order <- integer()
    state$split_order <- integer()
    state$desc <- list()
    .collect_party_nodes(object$node, state = state)

    rows <- do.call(rbind, state$rows)
    if (!nrow(rows) || !length(state$split_order)) {
        stop("Cannot plot a partykit tree with no splits.", call. = FALSE)
    }

    data <- partykit::data_party(object)
    var_names <- names(data)
    split <- rep("<leaf>", nrow(rows))
    split_label <- split
    idx <- match(state$split_order, rows$id)
    split[idx] <- var_names[rows$split_varid[idx]]
    split_map <- list()
    collect_split_labels <- function(node) {
        raw <- unclass(node)
        if (!is.null(raw$split)) {
            sp <- tryCatch(partykit::character_split(raw$split, data = data),
                           error = function(e) NULL)
            if (is.null(sp)) {
                label <- var_names[raw$split$varid]
            } else if (is.null(sp$levels) || !length(sp$levels)) {
                label <- sp$name
            } else {
                label <- paste0(sp$name, ": ", paste(sp$levels, collapse = ' | '))
            }
            split_map[[as.character(raw$id)]] <<- .format_decision_tree_rule(label)
        }
        if (!is.null(raw$kids) && length(raw$kids)) {
            invisible(lapply(raw$kids, collect_split_labels))
        }
    }
    collect_split_labels(object$node)
    split_label[idx] <- unlist(split_map[as.character(state$split_order)], use.names = FALSE)

    node_assign <- as.integer(stats::predict(object, newdata = data, type = "node"))
    response <- stats::predict(object, newdata = data, type = "response")
    if (is.matrix(response) || is.data.frame(response)) {
        response <- apply(response, 1L, function(x) paste(names(x), x, sep = "=", collapse = ", "))
    }

    is_modelparty <- inherits(object, 'modelparty')
    # A Surv response has no single value to print, so its tips show only `n`.
    is_surv <- .has_surv_response(data)
    prediction <- .party_prediction_vector(response, nrow(rows))
    n <- integer(nrow(rows))
    leaf_idx <- match(state$leaf_order, rows$id)
    for (i in seq_along(state$leaf_order)) {
        id <- state$leaf_order[i]
        hit <- which(node_assign == id)
        n[leaf_idx[i]] <- length(hit)
        if (length(hit) && !is_surv) {
            vals <- response[hit]
            if (is_modelparty && length(unique(vals)) > 1L) {
                prediction[leaf_idx[i]] <- sprintf('%.3f..%.3f', min(vals), max(vals))
            } else {
                prediction[leaf_idx[i]] <- vals[1L]
            }
        }
    }
    for (i in seq_len(nrow(rows))) {
        desc <- state$desc[[as.character(rows$id[i])]]
        n[i] <- sum(node_assign %in% desc)
    }

    n_tip <- length(state$leaf_order)
    phylo_node <- setNames(integer(nrow(rows)), rows$id)
    phylo_node[as.character(state$leaf_order)] <- seq_len(n_tip)
    phylo_node[as.character(state$split_order)] <- n_tip + seq_along(state$split_order)
    edge_rows <- !is.na(rows$parent)
    edge <- cbind(phylo_node[as.character(rows$parent[edge_rows])],
                  phylo_node[as.character(rows$id[edge_rows])])

    tip_label <- .party_tip_label(prediction[leaf_idx], n[leaf_idx])
    tree <- structure(
        list(
            edge = edge,
            edge.length = rep(1, nrow(edge)),
            tip.label = tip_label,
            Nnode = length(state$split_order),
            node.label = split_label[idx]
        ),
        class = "phylo"
    )

    list(
        tree = tree,
        rows = rows,
        phylo_node = unname(phylo_node),
        split = split,
        split_label = split_label,
        prediction = prediction,
        n = n
    )
}

#' Plot a partykit decision tree with ggtree
#'
#' Internal-node labels show the split rule and tip labels show the sample
#' count. The tip prediction depends on the tree: a single value is printed when
#' the leaf has a constant fit, a `min..max` range for `modelparty` leaves whose
#' fitted values vary, and no value at all for `Surv` responses. The returned
#' plot data carries `prediction` as numeric, factor or character accordingly.
#' This method supports `partykit::party` objects, including `constparty` and
#' `modelparty` subclasses.
#'
#' @rdname autoplot.party
#' @param object an object of class `party`
#' @param layout layout passed to [ggtree::ggtree()]
#' @param labels logical whether to add the default split-rule and tip-label
#' layers, default is TRUE. Set to FALSE to get a bare tree.
#' @param ... additional arguments passed to [ggtree::ggtree()]
#' @return a ggtree object
#' @method autoplot party
#' @export
#' @examples
#' if (requireNamespace("partykit", quietly = TRUE)) {
#'   fit <- partykit::ctree(Species ~ ., data = iris)
#'   autoplot(fit)
#' }
autoplot.party <- function(object, layout = "rectangular", labels = TRUE, ...) {
    converted <- .party_phylo(object)
    p <- ggtree::ggtree(converted$tree, layout = layout, ...)
    i <- match(p$data$node, converted$phylo_node)
    p$data$party_node <- converted$rows$id[i]
    p$data$split <- converted$split[i]
    p$data$split_label <- converted$split_label[i]
    p$data$prediction <- converted$prediction[i]
    p$data$n <- converted$n[i]
    if (!labels) {
        return(.add_decision_tree_layout(p, layout))
    }
    .add_decision_tree_labels(p, layout)
}
