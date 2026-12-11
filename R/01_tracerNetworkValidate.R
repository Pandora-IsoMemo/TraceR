.tracer_network_issue <- function(
  path = character(),
  row = integer(),
  field = character(),
  message = character()
) {
  data.frame(
    path = as.character(path),
    row = as.integer(row),
    field = as.character(field),
    message = as.character(message),
    stringsAsFactors = FALSE
  )
}

.tracer_network_append_issue <- function(issues, path, row, field, message) {
  rbind(issues, .tracer_network_issue(path, row, field, message))
}

.tracer_network_issue_rows <- function(path, issues) {
  if (nrow(issues) == 0L) {
    return(.tracer_network_issue()[FALSE, , drop = FALSE])
  }
  data.frame(
    path = rep(path, nrow(issues)),
    row = issues$row,
    field = issues$field,
    message = issues$message,
    stringsAsFactors = FALSE
  )
}

.tracer_network_content_issue_rows <- function(data, issues) {
  if (nrow(issues) == 0L) {
    return(.tracer_network_issue()[FALSE, , drop = FALSE])
  }
  paths <- vapply(issues$row, function(row) {
    if (is.na(row) || row < 1L || row > nrow(data) ||
        .tracer_table_is_missing(data$ID[[row]])) {
      return(.tracer_network_root)
    }
    .tracer_network_owner(data$ID[[row]])
  }, character(1))
  data.frame(
    path = paths,
    row = issues$row,
    field = issues$field,
    message = issues$message,
    stringsAsFactors = FALSE
  )
}

.tracer_network_structure_issues <- function(network) {
  issues <- .tracer_network_issue()[FALSE, , drop = FALSE]
  if (!inherits(network, "tracer_network")) {
    return(.tracer_network_issue(NA_character_, NA_integer_, "class", "Object must inherit from 'tracer_network'."))
  }
  if (!is.list(network) || !identical(names(network), "data")) {
    return(.tracer_network_issue(
      NA_character_, NA_integer_, "structure",
      "A tracer_network must contain only one canonical 'data' table."
    ))
  }
  data <- .tracer_network_data(network)
  table <- tryCatch(new_tracer_table(data), error = identity)
  if (inherits(table, "error")) {
    return(.tracer_network_issue(
      NA_character_, NA_integer_, "structure", conditionMessage(table)
    ))
  }

  ids <- data$ID
  missing_ids <- which(.tracer_table_is_missing(ids))
  for (row in missing_ids) {
    issues <- .tracer_network_append_issue(
      issues, .tracer_network_root, row, "ID",
      "A canonical network record must have an absolute ID."
    )
  }
  for (row in which(!.tracer_table_is_missing(ids))) {
    id <- ids[[row]]
    id_error <- .tracer_absolute_id_error(id)
    if (!is.null(id_error)) {
      issues <- .tracer_network_append_issue(issues, NA_character_, row, "ID", id_error)
      next
    }
    owner <- .tracer_network_owner(id)
    if (!identical(owner, .tracer_network_root)) {
      owner_key <- .tracer_id_key(owner)
      capsule_rows <- which(
        !.tracer_table_is_missing(ids) &
          .tracer_id_key(ids) == owner_key &
          !is.na(data$Type) & data$Type == "capsule"
      )
      if (length(capsule_rows) != 1L) {
        issues <- .tracer_network_append_issue(
          issues, owner, row, "ID",
          paste0("ID '", id, "' has no unique parent capsule '", owner, "'.")
        )
      } else if (!identical(owner, ids[[capsule_rows[[1L]]]])) {
        issues <- .tracer_network_append_issue(
          issues, owner, row, "ID",
          paste0("ID '", id, "' must use the canonical capitalization of parent '",
                 ids[[capsule_rows[[1L]]]], "'.")
        )
      }
    }
    if (!is.na(data$Type[[row]]) && data$Type[[row]] == "capsule") {
      capsule_error <- .tracer_capsule_id_error(.tracer_network_local_id(id))
      if (!is.null(capsule_error)) {
        issues <- .tracer_network_append_issue(issues, owner, row, "ID", capsule_error)
      }
    }
  }
  issues
}

.tracer_network_find_id <- function(network, id) {
  data <- .tracer_network_data(network)
  if (!is.character(id) || length(id) != 1L || is.na(id)) return(NA_integer_)
  which(!.tracer_table_is_missing(data$ID) &
    .tracer_id_key(data$ID) == .tracer_id_key(id))
}

.tracer_empty_removed_edges <- function() {
  data.frame(
    id = character(), from = character(), to = character(), reason = character(),
    stringsAsFactors = FALSE
  )
}

.tracer_empty_edge_changes <- function() {
  data.frame(
    old_id = character(), new_id = character(),
    from = character(), to = character(),
    stringsAsFactors = FALSE
  )
}

.tracer_edge_reference_issues <- function(network, data, row, errors) {
  edge_owner <- .tracer_network_owner(data$ID[[row]])
  for (field in c("From", "To")) {
    reference <- data[[field]][[row]]
    if (is.na(reference) || .tracer_table_is_missing(reference)) next
    target_rows <- .tracer_network_find_id(network, reference)
    if (length(target_rows) > 1L) {
      errors <- .tracer_network_append_issue(
        errors, edge_owner, row, field,
        paste0("Edge '", data$ID[[row]], "' has ambiguous endpoint '", reference, "'.")
      )
      next
    }
    if (length(target_rows) != 1L || is.na(target_rows)) next
    target_type <- data$Type[[target_rows]]
    if (is.na(target_type) || .tracer_table_is_missing(target_type)) next
    if (target_type == "edge") {
      errors <- .tracer_network_append_issue(
        errors, edge_owner, row, field,
        paste0("Edge '", data$ID[[row]], "' cannot reference another edge.")
      )
    }
  }
  errors
}

.tracer_edge_owner_issues <- function(network, data, row, errors) {
  edge_owner <- .tracer_network_owner(data$ID[[row]])
  from <- .tracer_network_endpoint_owner(network, data$From[[row]])
  to <- .tracer_network_endpoint_owner(network, data$To[[row]])
  if (is.null(from) || is.null(to)) return(errors)
  owner <- .tracer_network_edge_owner(network, data$From[[row]], data$To[[row]])
  if (!is.null(owner$error)) {
    .tracer_network_append_issue(
      errors, edge_owner, row, "From/To",
      paste0("Edge '", data$ID[[row]], "': ", owner$error)
    )
  } else if (!.tracer_id_equal(edge_owner, owner$owner)) {
    .tracer_network_append_issue(
      errors, edge_owner, row, "ID",
      paste0(
        "Edge '", data$ID[[row]], "' is owned by '", edge_owner,
        "' but its endpoints require owner '", owner$owner, "'."
      )
    )
  } else {
    errors
  }
}

#' Validate a canonical TraceR network
#'
#' Checks the network-wide table, absolute IDs, hierarchy, uniqueness and edge
#' references. Edges are owned by the lowest common ancestor of endpoint
#' levels; capsule-to-descendant links are errors. Unresolved references are
#' warnings.
#'
#' @param network Object to validate.
#' @return A list with `errors` and `warnings` data frames.
#' @export
validate_tracer_network <- function(network) {
  empty <- .tracer_network_issue()[FALSE, , drop = FALSE]
  errors <- .tracer_network_structure_issues(network)
  if (nrow(errors) > 0L) return(list(errors = errors, warnings = empty))

  data <- .tracer_network_data(network)
  content <- .tracer_table_content_issues(data)
  errors <- .tracer_network_content_issue_rows(data, content$errors)
  warnings <- .tracer_network_content_issue_rows(data, content$warnings)
  for (row in which(!is.na(data$Type) & data$Type == "edge")) {
    errors <- .tracer_edge_reference_issues(network, data, row, errors)
    errors <- .tracer_edge_owner_issues(network, data, row, errors)
  }
  list(errors = errors, warnings = warnings)
}

.tracer_repair_failure <- function(messages, removed_edges = .tracer_empty_removed_edges()) {
  list(ok = FALSE, errors = messages, removed_edges = removed_edges)
}

# Edge rows whose issues can be repaired by removing the edge, with the reasons.
.tracer_recoverable_edge_issues <- function(data, errors, warnings) {
  recoverable_error <- grepl(
    "cannot connect a capsule to one of its descendants|endpoints require owner",
    errors$message,
    ignore.case = TRUE
  )
  recoverable_warning <- grepl("unknown node or capsule ID", warnings$message, fixed = TRUE)
  rows <- unique(c(errors$row[recoverable_error], warnings$row[recoverable_warning]))
  rows <- rows[
    !is.na(rows) & rows >= 1L & rows <= nrow(data) &
      !is.na(data$Type[rows]) & data$Type[rows] == "edge"
  ]
  unclassified <- c(
    errors$row[recoverable_error & !errors$row %in% rows],
    warnings$row[recoverable_warning & !warnings$row %in% rows]
  )
  reasons <- vapply(rows, function(row) {
    paste(
      c(
        errors$message[recoverable_error & errors$row == row],
        warnings$message[recoverable_warning & warnings$row == row]
      ),
      collapse = "; "
    )
  }, character(1))
  list(
    rows = rows,
    reasons = reasons,
    blocking = errors$message[!recoverable_error],
    has_unclassified = length(unclassified) > 0L
  )
}

.tracer_network_import_repair_plan <- function(network) {
  validation <- validate_tracer_network(network)
  data <- .tracer_network_data(network)
  issues <- .tracer_recoverable_edge_issues(data, validation$errors, validation$warnings)
  if (length(issues$blocking) > 0L || issues$has_unclassified) {
    return(.tracer_repair_failure(c(
      issues$blocking,
      if (issues$has_unclassified) "Recoverable edge issues must identify an edge row."
    )))
  }
  if (length(issues$rows) == 0L) {
    return(list(ok = TRUE, network = network, removed_edges = .tracer_empty_removed_edges()))
  }

  rows <- issues$rows
  removed_edges <- data.frame(
    id = data$ID[rows], from = data$From[rows], to = data$To[rows],
    reason = issues$reasons, stringsAsFactors = FALSE
  )
  candidate <- .tracer_network_from_data(data[-rows, , drop = FALSE])
  repaired <- validate_tracer_network(candidate)
  if (nrow(repaired$errors) > 0L || nrow(repaired$warnings) > 0L) {
    return(.tracer_repair_failure(
      c(repaired$errors$message, repaired$warnings$message), removed_edges
    ))
  }
  list(ok = TRUE, network = candidate, removed_edges = removed_edges)
}
