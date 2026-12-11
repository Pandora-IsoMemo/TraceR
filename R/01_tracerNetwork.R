.tracer_network_data <- function(network) {
  if (inherits(network$data, "tracer_table")) network$data$data else network$data
}

.tracer_network_resolve_path <- function(network, path) {
  path <- .tracer_network_normalize_path(path)
  if (!inherits(network, "tracer_network") || !.tracer_network_valid_path(path)) {
    stop("A valid tracer_network and absolute capsule path are required.", call. = FALSE)
  }
  data <- .tracer_network_data(network)
  known <- c(.tracer_network_root, data$ID[!is.na(data$Type) & data$Type == "capsule"])
  matched <- which(.tracer_id_key(known) == .tracer_id_key(path))
  if (length(matched) != 1L) stop(paste0("No capsule exists at '", path, "'."), call. = FALSE)
  known[[matched]]
}

.tracer_network_from_data <- function(data) {
  data$ID <- .tracer_nfc(data$ID)
  for (field in c("From", "To")) data[[field]] <- .tracer_nfc(data[[field]])
  structure(list(data = data), class = "tracer_network")
}

#' The TraceR network class
#'
#' A `tracer_network` owns one canonical data frame containing every network
#' element. IDs are absolute and hierarchy is derived from their `Root.` path.
#'
#' @name tracer_network
#' @docType class
#' @aliases tracer_network
NULL

#' Create a canonical TraceR network
#'
#' @param data A structurally valid network-wide data frame or `tracer_table`.
#' @return A `tracer_network` containing one canonical table.
#' @export
new_tracer_network <- function(data = NULL) {
  if (is.null(data)) data <- new_tracer_table()
  if (inherits(data, "tracer_table")) data <- data$data
  if (!is.data.frame(data)) stop("'data' must be a data.frame or tracer_table.", call. = FALSE)
  schema <- tryCatch(new_tracer_table(data), error = identity)
  if (inherits(schema, "error")) stop(conditionMessage(schema), call. = FALSE)
  data <- schema$data
  network <- .tracer_network_from_data(data)
  issues <- .tracer_network_structure_issues(network)
  if (nrow(issues) > 0L) stop(paste(issues$message, collapse = " "), call. = FALSE)
  network
}

#' Retrieve a level-specific table projection
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule path, or `Root` for the root level.
#' @return A `tracer_table` projection containing records owned by `path`.
#' @export
get_tracer_table <- function(network, path = .tracer_network_root) {
  path <- .tracer_network_resolve_path(network, path)
  data <- .tracer_network_data(network)
  rows <- .tracer_network_level_rows(network, path)
  new_tracer_table(data[rows, , drop = FALSE])
}

.tracer_network_level_rows <- function(network, path) {
  data <- .tracer_network_data(network)
  owners <- vapply(data$ID, .tracer_network_owner, character(1))
  which(!is.na(owners) & owners == path)
}

#' Replace a level projection without changing its hierarchy
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule path.
#' @param table Replacement level table.
#' @return An updated `tracer_network`.
#' @export
set_tracer_table <- function(network, path, table) {
  path <- .tracer_network_resolve_path(network, path)
  if (!inherits(table, "tracer_table")) stop("'table' must be a tracer_table.", call. = FALSE)
  current <- get_tracer_table(network, path)
  old_capsules <- current$data$ID[current$data$Type == "capsule"]
  new_capsules <- table$data$ID[table$data$Type == "capsule"]
  if (!setequal(.tracer_id_key(old_capsules), .tracer_id_key(new_capsules))) {
    stop("Capsule rows must be changed through capsule hierarchy operations.", call. = FALSE)
  }
  if (any(vapply(table$data$ID[!is.na(table$data$ID)], .tracer_network_owner, character(1)) != path)) {
    stop("Every row ID must belong to the selected hierarchy level.", call. = FALSE)
  }
  data <- .tracer_network_data(network)
  owners <- vapply(data$ID, .tracer_network_owner, character(1))
  retained <- data[is.na(owners) | owners != path, , drop = FALSE]
  updated <- .tracer_network_from_data(rbind(retained, table$data))
  issues <- .tracer_network_structure_issues(updated)
  if (nrow(issues) > 0L) stop(paste(issues$message, collapse = " "), call. = FALSE)
  updated
}

#' List absolute capsule paths in a network
#'
#' @param network A `tracer_network`.
#' @return `Root` followed by capsule IDs in hierarchy order.
#' @export
tracer_network_paths <- function(network) {
  if (!inherits(network, "tracer_network")) stop("Object must inherit from 'tracer_network'.", call. = FALSE)
  data <- .tracer_network_data(network)
  capsules <- data$ID[!is.na(data$Type) & data$Type == "capsule"]
  if (length(capsules) == 0L) return(.tracer_network_root)
  depth <- lengths(strsplit(capsules, ".", fixed = TRUE))
  c(.tracer_network_root, capsules[order(depth, seq_along(capsules))])
}

#' List capsules owned by a hierarchy level
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule path, or `Root`.
#' @return Local capsule IDs in canonical table order.
#' @export
list_tracer_capsules <- function(network, path = .tracer_network_root) {
  table <- get_tracer_table(network, path)
  ids <- table$data$ID[!is.na(table$data$Type) & table$data$Type == "capsule"]
  vapply(ids, .tracer_network_local_id, character(1), USE.NAMES = FALSE)
}

.tracer_network_subnetwork_plan <- function(network, path = .tracer_network_root) {
  path <- .tracer_network_resolve_path(network, path)
  validation <- validate_tracer_network(network)
  if (nrow(validation$errors) > 0L) {
    stop(
      paste(c("Cannot export an invalid network:", validation$errors$message), collapse = "\n"),
      call. = FALSE
    )
  }

  data <- .tracer_network_data(network)
  owners <- vapply(data$ID, .tracer_network_owner, character(1))
  in_subtree <- if (identical(path, .tracer_network_root)) {
    rep(TRUE, nrow(data))
  } else {
    .tracer_id_key(owners) == .tracer_id_key(path) |
      startsWith(.tracer_id_key(owners), paste0(.tracer_id_key(path), "."))
  }
  if (!identical(path, .tracer_network_root)) {
    in_subtree <- in_subtree & .tracer_id_key(data$ID) != .tracer_id_key(path)
  }
  selected_elements <- which(in_subtree & !is.na(data$Type) & data$Type %in% c("node", "capsule"))
  element_keys <- .tracer_id_key(data$ID[selected_elements])
  edge_rows <- which(!is.na(data$Type) & data$Type == "edge")
  from_keys <- .tracer_id_key(data$From[edge_rows])
  to_keys <- .tracer_id_key(data$To[edge_rows])
  scope_keys <- element_keys
  if (!identical(path, .tracer_network_root)) {
    scope_keys <- c(scope_keys, .tracer_id_key(path))
  }
  touches_scope <- from_keys %in% scope_keys | to_keys %in% scope_keys
  included_edges <- edge_rows[from_keys %in% element_keys & to_keys %in% element_keys]
  excluded_rows <- edge_rows[(touches_scope | in_subtree[edge_rows]) & !edge_rows %in% included_edges]
  rows <- c(selected_elements, included_edges)
  subnetwork <- data[sort(rows), , drop = FALSE]

  id_map <- stats::setNames(vapply(subnetwork$ID, function(id) {
    if (identical(path, .tracer_network_root)) return(id)
    paste0(.tracer_network_root, substring(id, nchar(path) + 1L))
  }, character(1)), subnetwork$ID)
  subnetwork <- .tracer_network_rewrite_map(subnetwork, id_map)
  result <- new_tracer_network(subnetwork)
  result_validation <- validate_tracer_network(result)
  if (nrow(result_validation$errors) > 0L || nrow(result_validation$warnings) > 0L) {
    stop(
      paste(
        c(
          "The extracted subnetwork is not independently valid:",
          result_validation$errors$message,
          result_validation$warnings$message
        ),
        collapse = "\n"
      ),
      call. = FALSE
    )
  }

  list(
    network = result,
    excluded_edges = data.frame(
      id = data$ID[excluded_rows],
      from = data$From[excluded_rows],
      to = data$To[excluded_rows],
      stringsAsFactors = FALSE
    ),
    source_path = path
  )
}

.tracer_network_rebase <- function(network, destination_path) {
  if (!.tracer_network_valid_path(destination_path)) {
    stop("'destination_path' must be an absolute capsule path.", call. = FALSE)
  }
  data <- .tracer_network_data(network)
  ids <- data$ID[!.tracer_table_is_missing(data$ID)]
  id_map <- stats::setNames(
    paste0(destination_path, substring(ids, nchar(.tracer_network_root) + 1L)),
    ids
  )
  .tracer_network_from_data(.tracer_network_rewrite_map(data, id_map))
}

.tracer_network_replace <- function(network, data) {
  updated <- .tracer_network_from_data(data)
  issues <- .tracer_network_structure_issues(updated)
  if (nrow(issues) > 0L) stop(paste(issues$message, collapse = " "), call. = FALSE)
  updated
}

.tracer_network_rewrite_map <- function(data, id_map) {
  if (length(id_map) == 0L) return(data)
  old_keys <- .tracer_id_key(names(id_map))
  map_value <- function(value) {
    if (is.na(value) || .tracer_table_is_missing(value)) return(value)
    index <- match(.tracer_id_key(value), old_keys)
    if (!is.na(index)) return(unname(id_map[[index]]))
    value
  }
  data$ID <- vapply(data$ID, map_value, character(1), USE.NAMES = FALSE)
  for (field in c("From", "To")) {
    data[[field]] <- vapply(data[[field]], map_value, character(1), USE.NAMES = FALSE)
  }
  data
}

# Row-independent signatures let a candidate be compared with the network it was
# derived from even when rows were removed or renumbered.
.tracer_network_error_signatures <- function(network) {
  errors <- validate_tracer_network(network)$errors
  if (nrow(errors) == 0L) return(character())
  data <- .tracer_network_data(network)
  ids <- ifelse(
    !is.na(errors$row) & errors$row >= 1L & errors$row <= nrow(data),
    .tracer_id_key(data$ID[pmin(pmax(errors$row, 1L), nrow(data))]),
    ""
  )
  messages <- gsub("rows? [0-9, and]+", "rows", errors$message, ignore.case = TRUE)
  paste(ids, errors$field, messages, sep = "\r")
}

# With `baseline`, errors that already existed there are preserved so unrelated
# problems do not block an edit; only newly introduced errors are rejected.
.tracer_network_validate_transformation <- function(candidate, baseline = NULL) {
  validation <- validate_tracer_network(candidate)
  errors <- validation$errors
  if (!is.null(baseline) && nrow(errors) > 0L) {
    errors <- errors[
      !.tracer_network_error_signatures(candidate) %in% .tracer_network_error_signatures(baseline),
      , drop = FALSE
    ]
  }
  if (nrow(errors) > 0L) {
    stop(
      paste(c("The resulting network is invalid:", unique(errors$message)), collapse = "\n"),
      call. = FALSE
    )
  }
  candidate
}

# `allow_existing_duplicates` lets a targeted row repair pass while the network
# still contains duplicates that predate the change; the caller must reject new ones.
.tracer_network_validate_mapping <- function(network, candidate, allow_existing_duplicates = FALSE) {
  structure <- .tracer_network_structure_issues(candidate)
  if (nrow(structure) > 0L) stop(paste(structure$message, collapse = " "), call. = FALSE)
  data <- .tracer_network_data(candidate)
  keys <- .tracer_id_key(data$ID[!.tracer_table_is_missing(data$ID)])
  if (!allow_existing_duplicates && anyDuplicated(keys)) {
    stop("IDs must be unique without regard to case.", call. = FALSE)
  }
  candidate
}

#' Rename a node or edge using its local ID component
#'
#' @param network A `tracer_network`.
#' @param id Existing absolute ID.
#' @param new_local_id New local ID component.
#' @param row Optional canonical row index to disambiguate duplicate IDs.
#' @return An updated `tracer_network`.
#' @export
rename_tracer_element <- function(network, id, new_local_id, row = NULL) {
  data <- .tracer_network_data(network)
  if (is.null(row)) {
    matches <- .tracer_network_find_id(network, id)
    if (length(matches) != 1L) stop("Select one existing element to rename.", call. = FALSE)
    row <- matches[[1L]]
  } else if (!is.numeric(row) || length(row) != 1L || is.na(row) ||
             row != as.integer(row) || row < 1L || row > nrow(data) ||
             .tracer_id_key(data$ID[[row]]) != .tracer_id_key(id)) {
    stop("The selected row no longer matches the element to rename.", call. = FALSE)
  }
  if (!data$Type[[row]] %in% c("node", "edge")) stop("Only nodes and edges use element rename.", call. = FALSE)
  local_error <- .tracer_local_id_error(new_local_id)
  if (!is.null(local_error)) stop(local_error, call. = FALSE)
  new_local_id <- .tracer_nfc(new_local_id)
  old_id <- data$ID[[row]]
  old_id_count <- sum(
    !is.na(data$ID) & trimws(data$ID) != "" &
      .tracer_id_key(data$ID) == .tracer_id_key(old_id)
  )
  new_id <- .tracer_network_join(.tracer_network_owner(old_id), new_local_id)
  other_ids <- data$ID[-row]
  other_ids <- other_ids[!is.na(other_ids) & trimws(other_ids) != ""]
  if (.tracer_id_key(new_id) %in% .tracer_id_key(other_ids)) {
    stop(paste0("ID '", new_id, "' already exists."), call. = FALSE)
  }
  data$ID[[row]] <- new_id
  # Only node renames update edge endpoints; renaming an edge changes just its ID.
  if (data$Type[[row]] == "node" && old_id_count == 1L) {
    edge_rows <- which(!is.na(data$Type) & data$Type == "edge")
    rewritten <- .tracer_network_rewrite_map(
      data[edge_rows, , drop = FALSE], stats::setNames(new_id, old_id)
    )
    for (field in c("From", "To")) data[[field]][edge_rows] <- rewritten[[field]]
  }
  .tracer_network_validate_mapping(
    network, .tracer_network_from_data(data), allow_existing_duplicates = TRUE
  )
}

#' Add an empty capsule to the selected hierarchy level
#'
#' @param network A `tracer_network`.
#' @param parent_path Absolute parent path.
#' @param capsule_id Local capsule ID.
#' @return An updated `tracer_network`.
#' @export
add_tracer_capsule <- function(network, parent_path, capsule_id) {
  parent_path <- .tracer_network_resolve_path(network, parent_path)
  local_error <- .tracer_local_id_error(capsule_id)
  if (!is.null(local_error)) stop(local_error, call. = FALSE)
  capsule_error <- .tracer_capsule_id_error(capsule_id)
  if (!is.null(capsule_error)) stop(capsule_error, call. = FALSE)
  new_id <- .tracer_network_join(parent_path, .tracer_nfc(capsule_id))
  if (length(.tracer_network_find_id(network, new_id)) > 0L) {
    stop(paste0("ID '", new_id, "' already exists."), call. = FALSE)
  }
  data <- .tracer_network_data(network)
  row <- as.data.frame(
    stats::setNames(rep(list(""), ncol(data)), names(data)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  row$ID <- new_id
  row$Type <- "capsule"
  # The new ID was checked above, so only pre-existing duplicates can remain
  .tracer_network_validate_mapping(
    network, .tracer_network_from_data(rbind(data, row)), allow_existing_duplicates = TRUE
  )
}

#' Rename a capsule and all descendant IDs
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule ID.
#' @param new_id New local capsule ID.
#' @return An updated `tracer_network`.
#' @export
rename_tracer_capsule <- function(network, path, new_id) {
  data <- .tracer_network_data(network)
  matches <- .tracer_network_find_id(network, path)
  if (length(matches) != 1L || data$Type[[matches]] != "capsule") {
    stop("Select an existing capsule to rename.", call. = FALSE)
  }
  old_id <- data$ID[[matches]]
  local_error <- .tracer_local_id_error(new_id)
  if (!is.null(local_error)) stop(local_error, call. = FALSE)
  capsule_error <- .tracer_capsule_id_error(new_id)
  if (!is.null(capsule_error)) stop(capsule_error, call. = FALSE)
  new_id <- .tracer_network_join(.tracer_network_owner(old_id), .tracer_nfc(new_id))
  map_ids <- which(
    .tracer_id_key(data$ID) == .tracer_id_key(old_id) |
      startsWith(.tracer_id_key(data$ID), paste0(.tracer_id_key(old_id), "."))
  )
  id_map <- stats::setNames(vapply(map_ids, function(index) {
    suffix <- substring(data$ID[[index]], nchar(old_id) + 1L)
    paste0(new_id, suffix)
  }, character(1)), data$ID[map_ids])
  unmapped_rows <- setdiff(seq_len(nrow(data)), map_ids)
  if (any(.tracer_id_key(unname(id_map)) %in% .tracer_id_key(data$ID[unmapped_rows]))) {
    stop("The transformation would violate network-wide ID uniqueness.", call. = FALSE)
  }
  updated <- .tracer_network_rewrite_map(data, id_map)
  ownership <- .tracer_network_normalize_edge_owners(network, updated, id_map)
  candidate <- .tracer_network_validate_mapping(
    network, .tracer_network_from_data(ownership$data), allow_existing_duplicates = TRUE
  )
  .tracer_network_validate_transformation(candidate, baseline = network)
}

.tracer_network_delete_plan <- function(network, id, row = NULL) {
  data <- .tracer_network_data(network)
  if (is.null(row)) {
    matches <- .tracer_network_find_id(network, id)
    if (length(matches) != 1L) stop("Select one existing node or capsule to delete.", call. = FALSE)
    row <- matches[[1L]]
  } else if (!is.numeric(row) || length(row) != 1L || is.na(row) ||
             row != as.integer(row) || row < 1L || row > nrow(data) ||
             .tracer_id_key(data$ID[[row]]) != .tracer_id_key(id)) {
    stop("The selected row no longer matches the element to delete.", call. = FALSE)
  }
  if (!data$Type[[row]] %in% c("node", "capsule")) {
    stop("Only nodes and capsules have dependent elements to delete.", call. = FALSE)
  }
  id <- data$ID[[row]]
  deleted_rows <- if (data$Type[[row]] == "capsule") {
    which(
      .tracer_id_key(data$ID) == .tracer_id_key(id) |
        startsWith(.tracer_id_key(data$ID), paste0(.tracer_id_key(id), "."))
    )
  } else {
    row
  }
  deleted_ids <- data$ID[deleted_rows]
  deleted_keys <- .tracer_id_key(deleted_ids)
  edge_rows <- which(!is.na(data$Type) & data$Type == "edge")
  affected <- edge_rows[
    edge_rows %in% deleted_rows |
      .tracer_id_key(data$From[edge_rows]) %in% deleted_keys |
      .tracer_id_key(data$To[edge_rows]) %in% deleted_keys
  ]
  list(
    id = id,
    row = row,
    deleted_ids = deleted_ids,
    removed_edges = data.frame(
      id = data$ID[affected],
      from = data$From[affected],
      to = data$To[affected],
      stringsAsFactors = FALSE
    ),
    remove_rows = sort(unique(c(deleted_rows, affected)))
  )
}

#' Delete a node or capsule and all affected edges
#'
#' The caller should obtain user confirmation using the deletion plan before
#' applying this operation.
#'
#' @param network A `tracer_network`.
#' @param id Absolute node or capsule ID.
#' @param row Optional canonical row index to disambiguate duplicate IDs.
#' @return An updated `tracer_network`.
#' @export
remove_tracer_element <- function(network, id, row = NULL) {
  plan <- .tracer_network_delete_plan(network, id, row)
  data <- .tracer_network_data(network)
  candidate <- .tracer_network_from_data(data[-plan$remove_rows, , drop = FALSE])
  .tracer_network_validate_transformation(candidate, baseline = network)
}

.tracer_network_source_owner <- function(data) {
  ids <- data$ID[!.tracer_table_is_missing(data$ID)]
  if (length(ids) == 0L) return(.tracer_network_root)
  owners <- unique(vapply(ids, .tracer_network_owner, character(1)))
  if (length(owners) != 1L || anyNA(owners)) {
    stop("Imported table IDs must all belong to one hierarchy level.", call. = FALSE)
  }
  owners[[1L]]
}

#' Replace the contents of one hierarchy level
#'
#' Imported rows are rebased from their source owner to `path`. Descendants
#' and edges affected by their removal are included in the returned plan.
#'
#' @param network A `tracer_network`.
#' @param path Absolute path of the level to replace.
#' @param table Imported `tracer_table`.
#' @return A list with `network`, `removed_ids`, `removed_edges`, and warnings.
#' @export
replace_tracer_network_level <- function(network, path, table) {
  path <- .tracer_network_resolve_path(network, path)
  current <- get_tracer_table(network, path)
  if (!inherits(table, "tracer_table")) stop("'table' must be a tracer_table.", call. = FALSE)
  destination_columns <- names(.tracer_network_data(network))
  source_columns <- names(table$data)
  if (!setequal(source_columns, destination_columns)) {
    expected <- paste(destination_columns, collapse = ", ")
    received <- paste(source_columns, collapse = ", ")
    stop(
      paste0("Optional column names must match the network schema. Expected: [",
             expected, "]. Received: [", received, "]."),
      call. = FALSE
    )
  }
  imported <- table$data[, destination_columns, drop = FALSE]
  source_owner <- .tracer_network_source_owner(imported)
  id_map <- stats::setNames(
    vapply(imported$ID, function(id) {
      suffix <- substring(id, nchar(source_owner) + 1L)
      paste0(path, suffix)
    }, character(1)),
    imported$ID
  )
  # Same-level endpoints that match no imported row are rebased too, so they stay
  # unresolved references of the destination level instead of pointing at the source.
  endpoints <- unlist(imported[c("From", "To")], use.names = FALSE)
  endpoints <- unique(endpoints[!.tracer_table_is_missing(endpoints)])
  same_level <- vapply(endpoints, function(reference) {
    owner <- .tracer_network_owner(reference)
    !is.na(owner) && .tracer_id_key(owner) == .tracer_id_key(source_owner)
  }, logical(1))
  unresolved <- endpoints[same_level & !.tracer_id_key(endpoints) %in% .tracer_id_key(names(id_map))]
  if (length(unresolved) > 0L) {
    id_map <- c(id_map, stats::setNames(
      paste0(path, substring(unresolved, nchar(source_owner) + 1L)), unresolved
    ))
  }
  imported <- .tracer_network_rewrite_map(imported, id_map)

  data <- .tracer_network_data(network)
  owners <- vapply(data$ID, .tracer_network_owner, character(1))
  removed_rows <- which(!is.na(owners) &
    (owners == path | startsWith(owners, paste0(path, "."))))
  removed_ids <- data$ID[removed_rows]
  removed_keys <- .tracer_id_key(removed_ids)
  all_edges <- which(!is.na(data$Type) & data$Type == "edge")
  affected_edges <- all_edges[
    .tracer_id_key(data$From[all_edges]) %in% removed_keys |
      .tracer_id_key(data$To[all_edges]) %in% removed_keys
  ]
  removed_edge_rows <- sort(unique(c(
    intersect(all_edges, removed_rows),
    affected_edges
  )))
  removed_edges <- data.frame(
    id = data$ID[removed_edge_rows],
    from = data$From[removed_edge_rows],
    to = data$To[removed_edge_rows],
    stringsAsFactors = FALSE
  )
  rows_to_remove <- sort(unique(c(removed_rows, removed_edge_rows)))
  candidate <- .tracer_network_validate_mapping(
    network,
    .tracer_network_from_data(rbind(data[setdiff(seq_len(nrow(data)), rows_to_remove), , drop = FALSE], imported))
  )
  validation <- validate_tracer_network(candidate)
  if (nrow(validation$errors) > 0L) {
    stop(paste(validation$errors$message, collapse = "\n"), call. = FALSE)
  }
  list(
    network = candidate,
    removed_ids = removed_ids,
    removed_edges = removed_edges,
    warnings = validation$warnings$message,
    source_owner = source_owner
  )
}

#' Remove a capsule subtree and all affected edges
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule ID.
#' @return An updated `tracer_network`.
#' @export
remove_tracer_capsule <- function(network, path) {
  row <- .tracer_network_find_id(network, path)
  if (length(row) != 1L || .tracer_network_data(network)$Type[[row]] != "capsule") {
    stop("Select an existing capsule to delete.", call. = FALSE)
  }
  remove_tracer_element(network, path)
}

.tracer_collapse_empty_report <- function() {
  list(
    promoted_ids = data.frame(old_id = character(), new_id = character(), type = character()),
    updated_paths = data.frame(old_path = character(), new_path = character()),
    updated_edges = .tracer_empty_edge_changes(),
    removed_edges = data.frame(id = character(), from = character(), to = character()),
    summary = list(promoted_nodes = 0L, promoted_internal_edges = 0L,
                   promoted_capsules = 0L, removed_edges = 0L)
  )
}

#' Collapse a capsule into its parent level
#'
#' Promotes directly contained elements with underscore notation, preserves
#' internal edges and nested capsules, and removes edges connected to the
#' collapsed capsule without generating replacements.
#'
#' @param network A `tracer_network`.
#' @param path Absolute capsule ID.
#' @return A structured result containing the candidate network and report.
#' @export
collapse_tracer_capsule <- function(network, path) {
  report <- .tracer_collapse_empty_report()
  fail <- function(message) {
    c(
      list(
        success = FALSE, network = NULL,
        issues = .tracer_network_issue(path, NA_integer_, "operation", message),
        path = path
      ),
      report
    )
  }
  matches <- .tracer_network_find_id(network, path)
  data <- .tracer_network_data(network)
  if (length(matches) != 1L || data$Type[[matches]] != "capsule") {
    return(fail("Select an existing non-root capsule to collapse."))
  }
  path <- data$ID[[matches]]
  validation <- validate_tracer_network(network)
  if (nrow(validation$errors) > 0L) {
    return(fail(paste(
      c("Cannot collapse a network with content errors:", validation$errors$message),
      collapse = "\n"
    )))
  }

  parent <- .tracer_network_owner(path)
  parent_capsule <- .tracer_network_local_id(path)
  owner_paths <- vapply(data$ID, .tracer_network_owner, character(1))
  child_rows <- which(!is.na(owner_paths) & owner_paths == path)
  subtree_rows <- which(
    .tracer_id_key(data$ID) != .tracer_id_key(path) &
      startsWith(.tracer_id_key(data$ID), paste0(.tracer_id_key(path), "."))
  )
  subtree_edge_rows <- subtree_rows[
    !is.na(data$Type[subtree_rows]) & data$Type[subtree_rows] == "edge"
  ]
  internal_prefix <- paste0(.tracer_id_key(path), ".")
  for (row in subtree_edge_rows) {
    for (field in c("From", "To")) {
      reference <- data[[field]][[row]]
      if (!startsWith(.tracer_id_key(reference), internal_prefix) ||
          length(.tracer_network_find_id(network, reference)) == 1L) {
        next
      }
      return(fail(paste0(
        "Cannot collapse capsule because edge '", data$ID[[row]],
        "' has an unresolved internal endpoint '", reference,
        "' in field '", field, "'."
      )))
    }
  }

  subtree_ids <- data$ID[subtree_rows]
  id_map <- stats::setNames(vapply(subtree_ids, function(old_id) {
    relative <- substring(old_id, nchar(path) + 2L)
    parts <- strsplit(relative, ".", fixed = TRUE)[[1L]]
    paste(c(.tracer_network_join(parent, paste0(parent_capsule, "_", parts[[1L]])),
            parts[-1L]), collapse = ".")
  }, character(1)), subtree_ids)
  if (length(child_rows) > 0L) {
    report$promoted_ids <- data.frame(
      old_id = data$ID[child_rows],
      new_id = unname(id_map[match(data$ID[child_rows], names(id_map))]),
      type = data$Type[child_rows],
      stringsAsFactors = FALSE
    )
  }

  descendant_capsules <- which(
    !is.na(data$Type) & data$Type == "capsule" &
      .tracer_id_key(data$ID) %in% .tracer_id_key(subtree_ids)
  )
  for (index in descendant_capsules) {
    old_path <- data$ID[[index]]
    new_path <- unname(id_map[match(old_path, names(id_map))])
    report$updated_paths <- rbind(
      report$updated_paths,
      data.frame(old_path = old_path, new_path = new_path, stringsAsFactors = FALSE)
    )
  }

  all_edges <- which(!is.na(data$Type) & data$Type == "edge")
  connected <- all_edges[
    .tracer_id_key(data$From[all_edges]) == .tracer_id_key(path) |
      .tracer_id_key(data$To[all_edges]) == .tracer_id_key(path)
  ]
  report$removed_edges <- data.frame(
    id = data$ID[connected], from = data$From[connected], to = data$To[connected],
    stringsAsFactors = FALSE
  )

  remaining <- data[-c(matches, connected), , drop = FALSE]
  new_keys <- .tracer_id_key(unname(id_map))
  remaining_edges <- which(!is.na(remaining$Type) & remaining$Type == "edge")
  for (row in remaining_edges) {
    for (field in c("From", "To")) {
      reference <- remaining[[field]][[row]]
      if (.tracer_table_is_missing(reference) ||
          !.tracer_id_key(reference) %in% new_keys ||
          length(.tracer_network_find_id(network, reference)) > 0L) {
        next
      }
      return(fail(paste0(
        "Cannot collapse capsule because edge '", remaining$ID[[row]],
        "' has an unresolved ", field, " reference '", reference,
        "' that would resolve to a promoted ID."
      )))
    }
  }
  remaining <- .tracer_network_rewrite_map(remaining, id_map)
  ownership <- tryCatch(
    .tracer_network_normalize_edge_owners(network, remaining, id_map),
    error = identity
  )
  if (inherits(ownership, "error")) return(fail(conditionMessage(ownership)))
  remaining <- ownership$data
  candidate <- tryCatch(
    .tracer_network_validate_transformation(
      .tracer_network_validate_mapping(network, .tracer_network_from_data(remaining))
    ),
    error = identity
  )
  if (inherits(candidate, "error")) return(fail(conditionMessage(candidate)))
  candidate_validation <- validate_tracer_network(candidate)
  if (nrow(candidate_validation$errors) > 0L) {
    return(fail(paste(
      c("Cannot collapse capsule because the resulting network has content errors:",
        candidate_validation$errors$message),
      collapse = "\n"
    )))
  }

  report$summary <- list(
    promoted_nodes = sum(report$promoted_ids$type == "node"),
    promoted_internal_edges = sum(report$promoted_ids$type == "edge"),
    promoted_capsules = sum(report$promoted_ids$type == "capsule"),
    removed_edges = nrow(report$removed_edges)
  )
  report$updated_edges <- .tracer_network_edge_id_changes(network, candidate, id_map)
  c(
    list(
      success = TRUE, network = candidate,
      issues = .tracer_network_issue()[FALSE, , drop = FALSE],
      path = path
    ),
    report
  )
}

#' Compare two TraceR networks
#'
#' @param x,y Objects to compare.
#' @return `TRUE` when canonical table columns and values match, regardless of
#'   row order.
#' @export
tracer_network_data_identical <- function(x, y) {
  if (!inherits(x, "tracer_network") || !inherits(y, "tracer_network")) return(FALSE)
  left <- .tracer_network_data(x)
  right <- .tracer_network_data(y)
  if (!identical(names(left), names(right)) || nrow(left) != nrow(right)) return(FALSE)
  row_order <- function(data) {
    do.call(order, c(lapply(data, identity), list(na.last = TRUE, method = "radix")))
  }
  identical(
    lapply(left[row_order(left), , drop = FALSE], unname),
    lapply(right[row_order(right), , drop = FALSE], unname)
  )
}

#' Create an empty network deletion plan for UI confirmation
#'
#' @param network A `tracer_network`.
#' @param id Absolute node or capsule ID.
#' @param row Optional canonical row index to disambiguate duplicate IDs.
#' @return A plan listing deleted IDs and affected edges.
#' @export
tracer_network_delete_plan <- function(network, id, row = NULL) {
  .tracer_network_delete_plan(network, id, row)
}

.tracer_collapse_failure_result <- function(path, error) {
  c(
    list(
      success = FALSE, network = NULL,
      issues = .tracer_network_issue(path, NA_integer_, "operation", conditionMessage(error)),
      path = path
    ),
    .tracer_collapse_empty_report()
  )
}
