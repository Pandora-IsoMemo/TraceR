#' Convert objects to DiagrammeR graph tables
#'
#' Converts supported TraceR objects to a list containing DiagrammeR node and
#' edge data frames.
#'
#' @param x Object to convert.
#' @param ... Additional arguments passed to methods.
#' @return A list with `nodes` and `edges` data frames.
#' @export
#' @examples
#' table <- new_tracer_table()
#' as.graph_tables(table)
as.graph_tables <- function(x, ...) {
  UseMethod("as.graph_tables")
}

.tracer_graph_label_formats <- c(
  "LocalID: Label",
  "Label",
  "LocalID",
  "Path.LocalID: Label",
  "Path.LocalID"
)
.tracer_graph_default_label_format <- "LocalID: Label"

.tracer_graph_visualization_defaults <- function() {
  list(
    show_node_labels = TRUE,
    show_capsule_labels = TRUE,
    show_edge_labels = TRUE,
    show_edge_counts = TRUE,
    node_fontsize = 14,
    capsule_fontsize = 14,
    edge_fontsize = 14,
    node_fillcolor = "#E3F0FB",
    node_bordercolor = "#386FA4",
    capsule_fillcolor = "#D9F0ED",
    capsule_bordercolor = "#176B66",
    node_size = 0.5,
    capsule_width = 0.75,
    capsule_height = 0.5
  )
}

.tracer_graph_visualization_settings <- function(settings = list()) {
  defaults <- .tracer_graph_visualization_defaults()
  values <- lapply(names(defaults), function(name) {
    if (name %in% names(settings)) settings[[name]] else defaults[[name]]
  })
  stats::setNames(values, names(defaults))
}

.tracer_graph_visualization_error <- function(settings) {
  settings <- .tracer_graph_visualization_settings(settings)
  errors <- character()

  logical_names <- c(
    "show_node_labels", "show_capsule_labels",
    "show_edge_labels", "show_edge_counts"
  )
  valid_logical <- vapply(logical_names, function(name) {
    value <- settings[[name]]
    is.logical(value) && length(value) == 1L && !is.na(value)
  }, logical(1))
  errors <- c(errors, logical_names[!valid_logical])

  numeric_ranges <- list(
    node_fontsize = c(6, 24),
    capsule_fontsize = c(6, 24),
    edge_fontsize = c(6, 24),
    node_size = c(0.3, 2),
    capsule_width = c(0.5, 4),
    capsule_height = c(0.3, 2)
  )
  valid_numeric <- vapply(names(numeric_ranges), function(name) {
    value <- settings[[name]]
    range <- numeric_ranges[[name]]
    is.numeric(value) && length(value) == 1L && is.finite(value) &&
      value >= range[[1L]] && value <= range[[2L]]
  }, logical(1))
  errors <- c(errors, names(numeric_ranges)[!valid_numeric])

  color_names <- c(
    "node_fillcolor", "node_bordercolor",
    "capsule_fillcolor", "capsule_bordercolor"
  )
  valid_colors <- vapply(color_names, function(name) {
    value <- settings[[name]]
    is.character(value) && length(value) == 1L && !is.na(value) &&
      grepl("^#[[:xdigit:]]{6}$", value)
  }, logical(1))
  errors <- c(errors, color_names[!valid_colors])

  if (length(errors) == 0L) return(NULL)
  paste0("Invalid visualization settings: ", paste(errors, collapse = ", "), ".")
}

.tracer_apply_graph_visualization <- function(graph_tables, settings) {
  settings <- .tracer_graph_visualization_settings(settings)
  error <- .tracer_graph_visualization_error(settings)
  if (!is.null(error)) stop(error, call. = FALSE)

  nodes <- graph_tables$nodes
  is_capsule <- nodes$tracer_type == "capsule"
  show_labels <- ifelse(
    is_capsule, settings$show_capsule_labels, settings$show_node_labels
  )
  nodes$label[!show_labels] <- " "
  nodes$fillcolor <- toupper(ifelse(is_capsule, settings$capsule_fillcolor, settings$node_fillcolor))
  nodes$color <- toupper(ifelse(is_capsule, settings$capsule_bordercolor, settings$node_bordercolor))
  nodes$fixedsize <- rep("false", nrow(nodes))
  defaults <- .tracer_graph_visualization_defaults()
  if (settings$node_fontsize != defaults$node_fontsize ||
      settings$capsule_fontsize != defaults$capsule_fontsize) {
    nodes$fontsize <- ifelse(is_capsule, settings$capsule_fontsize, settings$node_fontsize)
  }
  if (settings$node_size != defaults$node_size ||
      settings$capsule_width != defaults$capsule_width ||
      settings$capsule_height != defaults$capsule_height) {
    nodes$width <- ifelse(is_capsule, settings$capsule_width, settings$node_size)
    nodes$height <- ifelse(is_capsule, settings$capsule_height, settings$node_size)
  }

  edges <- graph_tables$edges
  if (!settings$show_edge_labels) edges$label[] <- " "
  if (!settings$show_edge_counts) edges$headlabel[] <- NA_character_
  if (settings$edge_fontsize != defaults$edge_fontsize) {
    edges$fontsize <- rep(settings$edge_fontsize, nrow(edges))
    edges$labelfontsize <- rep(settings$edge_fontsize, nrow(edges))
  }

  list(nodes = nodes, edges = edges)
}

#' Convert a `tracer_table` to DiagrammeR graph tables
#'
#' Node and capsule rows become graph nodes; edge rows become directed graph
#' edges. Graph node IDs are assigned sequentially in table order, with the
#' original IDs retained in `tracer_id`. Node and capsule types are retained in
#' `type` and `tracer_type`; original unique identifiers are retained in
#' `tracer_unique_identifier`.
#'
#' Nodes use circles and a blue palette, while capsules use rounded boxes and a
#' teal palette. `label_format` controls whether graph labels use local IDs,
#' absolute IDs, and/or table labels. Missing labels fall back to the ID, using
#' an absolute ID for the `Label` format. The Network tab applies its
#' visualization controls to the derived graph separately from this conversion.
#'
#' Conversion fails if validation reports errors or unresolved references.
#' Completely blank editing rows are ignored. IDs and references remain
#' absolute in the graph's `tracer_id` metadata.
#'
#' @param x A structurally valid `tracer_table`.
#' @param label_format One of `LocalID: Label`, `Label`, `LocalID`,
#'   `Path.LocalID: Label`, or `Path.LocalID`.
#' @param ... Unused.
#' @return A list with DiagrammeR-compatible `nodes` and `edges` data frames.
#' @export
#' @examples
#' table <- new_tracer_table()
#' graph_tables <- as.graph_tables(table)
as.graph_tables.tracer_table <- function(
  x,
  label_format = .tracer_graph_default_label_format,
  ...
) {
  if (!is.character(label_format) || length(label_format) != 1L ||
      is.na(label_format) || !label_format %in% .tracer_graph_label_formats) {
    stop(
      paste0(
        "'label_format' must be one of: ",
        paste(.tracer_graph_label_formats, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  validation <- validate_tracer_table(x)
  if (nrow(validation$errors) > 0L) {
    stop(
      paste(
        c("Cannot convert tracer_table with validation errors:", validation$errors$message),
        collapse = "\n"
      ),
      call. = FALSE
    )
  }
  if (nrow(validation$warnings) > 0L) {
    stop(
      paste(
        c("Cannot convert tracer_table with unresolved edge references:", validation$warnings$message),
        collapse = "\n"
      ),
      call. = FALSE
    )
  }

  data <- x$data
  if (nrow(data) == 0L) {
    blank_rows <- logical()
  } else {
    blank_rows <- vapply(seq_len(nrow(data)), function(row) {
      all(vapply(data[row, , drop = FALSE], function(column) .tracer_table_is_missing(column[[1L]]), logical(1)))
    }, logical(1))
  }

  element_rows <- which(!blank_rows & data$Type %in% c("node", "capsule"))
  edge_rows <- which(!blank_rows & data$Type == "edge")
  element_ids <- data$ID[element_rows]
  graph_ids <- seq_along(element_rows)
  id_map <- stats::setNames(as.integer(graph_ids), .tracer_id_key(element_ids))

  node_type <- data$Type[element_rows]
  format_labels <- function(ids, labels) {
    if (length(ids) == 0L) return(character())
    missing <- .tracer_table_is_missing(labels)
    local_ids <- vapply(ids, .tracer_network_local_id, character(1))
    switch(
      label_format,
      "LocalID: Label" = ifelse(missing, local_ids, paste(local_ids, labels, sep = ": ")),
      "Label" = ifelse(missing, ids, labels),
      "LocalID" = local_ids,
      "Path.LocalID: Label" = ifelse(missing, ids, paste(ids, labels, sep = ": ")),
      "Path.LocalID" = ids
    )
  }

  node_labels <- format_labels(data$ID[element_rows], data$Label[element_rows])
  is_capsule <- node_type == "capsule"
  node_shapes <- rep("circle", length(element_rows))
  node_shapes[is_capsule] <- "box"
  node_styles <- rep("filled", length(element_rows))
  node_styles[is_capsule] <- "rounded,filled"
  node_fillcolors <- rep("#E3F0FB", length(element_rows))
  node_fillcolors[is_capsule] <- "#D9F0ED"
  node_colors <- rep("#386FA4", length(element_rows))
  node_colors[is_capsule] <- "#176B66"

  nodes <- DiagrammeR::create_node_df(
    n = length(element_rows),
    type = node_type,
    label = node_labels,
    shape = node_shapes,
    style = node_styles,
    fillcolor = node_fillcolors,
    color = node_colors,
    fontcolor = "#1F2937",
    tracer_id = data$ID[element_rows],
    tracer_type = node_type,
    tracer_unique_identifier = data[["Unique identifier"]][element_rows]
  )

  edge_labels <- format_labels(data$ID[edge_rows], data$Label[edge_rows])
  from_keys <- .tracer_id_key(data$From[edge_rows])
  to_keys <- .tracer_id_key(data$To[edge_rows])
  edges <- DiagrammeR::create_edge_df(
    from = as.integer(unname(id_map[from_keys])),
    to = as.integer(unname(id_map[to_keys])),
    rel = rep("edge", length(edge_rows)),
    label = edge_labels,
    tracer_id = data$ID[edge_rows],
    tracer_type = data$Type[edge_rows],
    tracer_unique_identifier = data[["Unique identifier"]][edge_rows]
  )

  list(nodes = nodes, edges = edges)
}

.tracer_network_project_endpoint <- function(id, path) {
  id_parts <- .tracer_network_path_components(id)
  path_parts <- .tracer_network_path_components(path)
  depth <- length(path_parts)
  if (length(id_parts) <= depth ||
      !identical(id_parts[seq_len(depth)], path_parts)) {
    if (.tracer_id_equal(id, path)) return(id)
    stop(
      paste0("Endpoint '", id, "' is not contained by graph level '", path, "'."),
      call. = FALSE
    )
  }
  paste(id_parts[seq_len(depth + 1L)], collapse = ".")
}

.tracer_graph_tables_for_network <- function(
  network,
  path,
  label_format = .tracer_graph_default_label_format
) {
  path <- .tracer_network_resolve_path(network, path)
  validation <- validate_tracer_network(network)
  selected_issues <- function(issues) {
    issues[is.na(issues$path) | .tracer_id_key(issues$path) == .tracer_id_key(path), , drop = FALSE]
  }
  errors <- selected_issues(validation$errors)
  warnings <- selected_issues(validation$warnings)
  if (nrow(errors) > 0L || nrow(warnings) > 0L) {
    stop(
      paste(
        c(
          "Cannot render this hierarchy level:",
          errors$message,
          warnings$message
        ),
        collapse = "\n"
      ),
      call. = FALSE
    )
  }

  data <- .tracer_network_data(network)
  owners <- vapply(data$ID, .tracer_network_owner, character(1))
  visible_rows <- which(
    .tracer_id_key(owners) == .tracer_id_key(path) &
      !is.na(data$Type) & data$Type %in% c("node", "capsule")
  )
  edge_rows <- which(
    .tracer_id_key(owners) == .tracer_id_key(path) &
      !is.na(data$Type) & data$Type == "edge"
  )
  project_endpoint <- function(reference) {
    endpoint <- .tracer_network_endpoint_owner(network, reference)
    .tracer_network_project_endpoint(endpoint$id, path)
  }
  projected_from <- vapply(data$From[edge_rows], project_endpoint, character(1))
  projected_to <- vapply(data$To[edge_rows], project_endpoint, character(1))
  group_keys <- paste(projected_from, projected_to, sep = "\034")
  unique_keys <- unique(group_keys)
  group_index <- match(group_keys, unique_keys)
  groups <- split(
    seq_along(edge_rows),
    factor(group_index, levels = seq_along(unique_keys))
  )

  edge_representatives <- vapply(groups, function(group) edge_rows[group[[1L]]], integer(1))
  projected_data <- data[c(visible_rows, edge_representatives), , drop = FALSE]
  if (length(groups) > 0L) {
    projected_data$From[seq_along(groups) + length(visible_rows)] <- vapply(
      groups, function(group) projected_from[group[[1L]]], character(1)
    )
    projected_data$To[seq_along(groups) + length(visible_rows)] <- vapply(
      groups, function(group) projected_to[group[[1L]]], character(1)
    )
  }
  graph_tables <- as.graph_tables(
    new_tracer_table(projected_data),
    label_format = label_format
  )

  counts <- lengths(groups)
  underlying_ids <- lapply(groups, function(group) data$ID[edge_rows[group]])
  labels <- lapply(groups, function(group) data$Label[edge_rows[group]])
  for (index in seq_along(groups)) {
    if (counts[[index]] <= 1L) next
    present <- !.tracer_table_is_missing(labels[[index]])
    common_label <- all(present) && length(unique(labels[[index]])) == 1L
    if (!common_label) graph_tables$edges$label[[index]] <- " "
  }
  graph_tables$edges$headlabel <- ifelse(counts > 1L, paste0("#", counts), NA_character_)
  graph_tables$edges$labelfontcolor <- ifelse(counts > 1L, "#B45309", NA_character_)
  graph_tables$edges$tracer_count <- as.integer(counts)
  graph_tables$edges$tracer_edge_ids <- vapply(
    underlying_ids, paste, collapse = "\n", character(1)
  )
  graph_tables
}