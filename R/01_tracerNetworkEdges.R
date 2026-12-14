.tracer_edge_endpoints_resolve <- function(network, from, to) {
  resolves <- function(reference) {
    is.character(reference) && length(reference) == 1L && !is.na(reference) &&
      is.null(.tracer_absolute_id_error(reference)) &&
      !is.null(.tracer_network_endpoint_owner(network, reference))
  }
  resolves(from) && resolves(to)
}

# An edge that was already unresolved keeps its owner while its endpoints are
# repaired one cell at a time; relocation happens once both endpoints resolve.
.tracer_plan_unresolved_edge_update <- function(network, data, row, from, to) {
  unchanged_fields <- c(
    if (identical(data$From[[row]], from)) "From",
    if (identical(data$To[[row]], to)) "To"
  )
  baseline_errors <- validate_tracer_network(network)$errors
  data$From[[row]] <- from
  data$To[[row]] <- to
  candidate <- .tracer_network_from_data(data)
  candidate_errors <- validate_tracer_network(candidate)$errors
  row_errors <- candidate_errors[candidate_errors$row == row, , drop = FALSE]
  # An untouched malformed endpoint must not block repair of the other endpoint.
  baseline_errors <- baseline_errors[
    baseline_errors$row == row & baseline_errors$field %in% unchanged_fields,
    , drop = FALSE
  ]
  existing <- paste(row_errors$field, row_errors$message) %in%
    paste(baseline_errors$field, baseline_errors$message)
  row_errors <- row_errors[!existing, , drop = FALSE]
  if (nrow(row_errors) > 0L) {
    stop(paste(unique(row_errors$message), collapse = "\n"), call. = FALSE)
  }
  owner <- .tracer_network_owner(data$ID[[row]])
  list(
    network = candidate, old_id = data$ID[[row]], id = data$ID[[row]],
    old_owner = owner, owner = owner, ownership_changed = FALSE
  )
}

.tracer_plan_edge_update <- function(network, row, from, to) {
  data <- .tracer_network_data(network)
  if (!is.numeric(row) || length(row) != 1L || is.na(row) ||
      row != as.integer(row) || row < 1L || row > nrow(data) ||
      !identical(data$Type[[row]], "edge")) {
    stop("Select one existing edge to edit.", call. = FALSE)
  }
  was_unresolved <- !.tracer_edge_endpoints_resolve(network, data$From[[row]], data$To[[row]])
  if (was_unresolved && !.tracer_edge_endpoints_resolve(network, from, to)) {
    return(.tracer_plan_unresolved_edge_update(network, data, row, from, to))
  }
  for (reference in list(from, to)) {
    if (!is.character(reference) || length(reference) != 1L || is.na(reference)) {
      stop("Edge endpoints must be non-empty absolute IDs.", call. = FALSE)
    }
    reference_error <- .tracer_absolute_id_error(reference)
    if (!is.null(reference_error)) stop(reference_error, call. = FALSE)
    endpoint <- .tracer_network_endpoint_owner(network, reference)
    if (is.null(endpoint)) {
      stop(paste0("Endpoint '", reference, "' must identify an existing node or capsule."), call. = FALSE)
    }
  }

  owner <- .tracer_network_edge_owner(network, from, to)
  if (!is.null(owner$error)) stop(owner$error, call. = FALSE)
  old_id <- data$ID[[row]]
  new_id <- .tracer_network_join(owner$owner, .tracer_network_local_id(old_id))
  conflicts <- which(
    seq_len(nrow(data)) != row &
      !.tracer_table_is_missing(data$ID) &
      .tracer_id_key(data$ID) == .tracer_id_key(new_id)
  )
  if (length(conflicts) > 0L) {
    stop(
      paste0("ID '", new_id, "' already exists. Choose a different local ID first."),
      call. = FALSE
    )
  }

  data$ID[[row]] <- new_id
  data$From[[row]] <- from
  data$To[[row]] <- to
  candidate <- .tracer_network_validate_transformation(
    .tracer_network_from_data(data), baseline = network
  )
  candidate_errors <- validate_tracer_network(candidate)$errors
  row_errors <- candidate_errors[candidate_errors$row == row, , drop = FALSE]
  if (nrow(row_errors) > 0L) {
    stop(paste(unique(row_errors$message), collapse = "\n"), call. = FALSE)
  }

  list(
    network = candidate,
    old_id = old_id,
    id = new_id,
    old_owner = .tracer_network_owner(old_id),
    owner = owner$owner,
    ownership_changed = !.tracer_id_equal(.tracer_network_owner(old_id), owner$owner)
  )
}

.tracer_plan_edge_creation <- function(network, path, local_id, from, to, attributes = NULL) {
  path <- .tracer_network_resolve_path(network, path)
  local_error <- .tracer_local_id_error(local_id)
  if (!is.null(local_error)) stop(local_error, call. = FALSE)
  data <- .tracer_network_data(network)
  new_id <- .tracer_network_join(path, .tracer_nfc(local_id))
  if (length(.tracer_network_find_id(network, new_id)) > 0L) {
    stop(paste0("ID '", new_id, "' already exists."), call. = FALSE)
  }
  row_data <- as.data.frame(
    stats::setNames(rep(list(""), ncol(data)), names(data)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  row_data$ID <- new_id
  row_data$Type <- "edge"
  if (!is.null(attributes)) {
    unknown <- setdiff(names(attributes), names(row_data))
    if (length(unknown) > 0L) {
      stop(paste0("Unknown edge attributes: ", paste(unknown, collapse = ", "), "."), call. = FALSE)
    }
    row_data[1L, names(attributes)] <- attributes
  }
  candidate <- .tracer_network_from_data(rbind(data, row_data))
  result <- .tracer_plan_edge_update(candidate, nrow(candidate$data), from, to)
  result$old_id <- NULL
  result$old_owner <- path
  result$ownership_changed <- !.tracer_id_equal(path, result$owner)
  result
}

.tracer_same_text <- function(x, y) !is.na(x) & !is.na(y) & x == y

# Returns a function giving the rows of `original` edges that become `new_id`
# once `id_map` is applied. Mapped IDs are computed once and indexed by folded ID.
.tracer_original_edge_lookup <- function(original, original_edges, id_map) {
  keys <- .tracer_id_key(original$ID[original_edges])
  map_index <- match(keys, .tracer_id_key(names(id_map)))
  mapped <- ifelse(is.na(map_index), keys, .tracer_id_key(unname(id_map)[map_index]))
  rows_by_key <- split(original_edges, mapped)
  function(new_id) {
    rows <- rows_by_key[[.tracer_id_key(new_id)]]
    if (is.null(rows)) integer() else rows
  }
}

.tracer_network_normalize_edge_owners <- function(network, data, id_map = character()) {
  id_keys <- .tracer_id_key(data$ID[!.tracer_table_is_missing(data$ID)])
  original_keys <- .tracer_id_key(.tracer_network_data(network)$ID)
  new_duplicates <- setdiff(id_keys[duplicated(id_keys)], original_keys[duplicated(original_keys)])
  if (length(new_duplicates) > 0L) {
    stop("The transformation would violate network-wide ID uniqueness.", call. = FALSE)
  }
  candidate <- .tracer_network_from_data(data)
  edge_rows <- which(!is.na(data$Type) & data$Type == "edge")
  changes <- .tracer_empty_edge_changes()

  original <- .tracer_network_data(network)
  original_edges <- which(!is.na(original$Type) & original$Type == "edge")
  original_rows <- .tracer_original_edge_lookup(original, original_edges, id_map)
  map_keys <- .tracer_id_key(names(id_map))
  for (row in edge_rows) {
    # Edges the operation did not touch keep their ID and ownership as they are
    matches <- original_rows(data$ID[[row]])
    if (any(
      .tracer_same_text(original$From[matches], data$From[[row]]) &
        .tracer_same_text(original$To[matches], data$To[[row]])
    )) {
      next
    }
    from <- .tracer_network_endpoint_owner(candidate, data$From[[row]])
    to <- .tracer_network_endpoint_owner(candidate, data$To[[row]])
    if (is.null(from) || is.null(to)) {
      old_id <- data$ID[[row]]
      old_match <- original_rows(old_id)
      if (length(old_match) == 1L) {
        old_row <- old_match[[1L]]
        if (!identical(original$From[[old_row]], data$From[[row]]) ||
            !identical(original$To[[old_row]], data$To[[row]])) {
          stop(
            paste0(
              "Cannot change edge ownership while an endpoint is unresolved. ",
              "Repair edge '", old_id, "' before this operation."
            ),
            call. = FALSE
          )
        }
        old_owner <- .tracer_network_owner(original$ID[[old_row]])
        owner_map_index <- match(.tracer_id_key(old_owner), map_keys)
        expected_owner <- if (!is.na(owner_map_index)) {
          unname(id_map[[owner_map_index]])
        } else {
          old_owner
        }
        if (!.tracer_id_equal(.tracer_network_owner(data$ID[[row]]), expected_owner)) {
          stop(
            paste0(
              "Cannot determine the required owner for unresolved edge '",
              old_id, "'. Repair its endpoints before this operation."
            ),
            call. = FALSE
          )
        }
      }
      next
    }

    owner <- .tracer_network_edge_owner(candidate, data$From[[row]], data$To[[row]])
    if (!is.null(owner$error)) {
      # An invalid edge that was already invalid before the operation is left for
      # baseline-aware validation instead of blocking unrelated edits.
      old_match <- original_rows(data$ID[[row]])
      if (length(old_match) == 1L &&
          !is.null(.tracer_network_edge_owner(
            network, original$From[[old_match]], original$To[[old_match]]
          )$error)) {
        next
      }
      stop(paste0("Edge '", data$ID[[row]], "': ", owner$error), call. = FALSE)
    }
    old_id <- data$ID[[row]]
    new_id <- .tracer_network_join(owner$owner, .tracer_network_local_id(old_id))
    if (!.tracer_id_equal(old_id, new_id)) {
      conflicts <- which(
        seq_len(nrow(data)) != row &
          !.tracer_table_is_missing(data$ID) &
          .tracer_id_key(data$ID) == .tracer_id_key(new_id)
      )
      if (length(conflicts) > 0L) {
        stop("The transformation would violate network-wide ID uniqueness.", call. = FALSE)
      }
    }
    data$ID[[row]] <- new_id
    if (!.tracer_id_equal(old_id, new_id)) {
      changes[nrow(changes) + 1L, ] <- list(old_id, new_id, data$From[[row]], data$To[[row]])
    }
    candidate <- .tracer_network_from_data(data)
  }

  list(data = data, changes = changes)
}

.tracer_network_edge_id_changes <- function(network, candidate, id_map = character()) {
  original <- .tracer_network_data(network)
  updated <- .tracer_network_data(candidate)
  edge_rows <- which(!is.na(original$Type) & original$Type == "edge")
  changes <- .tracer_empty_edge_changes()
  for (row in edge_rows) {
    old_id <- original$ID[[row]]
    map_index <- if (length(id_map) > 0L) {
      match(.tracer_id_key(old_id), .tracer_id_key(names(id_map)))
    } else {
      NA_integer_
    }
    expected_id <- if (!is.na(map_index)) unname(id_map[[map_index]]) else old_id
    candidate_row <- which(
      !is.na(updated$Type) & updated$Type == "edge" &
        .tracer_id_key(updated$ID) == .tracer_id_key(expected_id)
    )
    if (length(candidate_row) != 1L) next
    new_id <- updated$ID[[candidate_row]]
    if (!.tracer_id_equal(old_id, new_id)) {
      changes[nrow(changes) + 1L, ] <- list(
        old_id, new_id, updated$From[[candidate_row]], updated$To[[candidate_row]]
      )
    }
  }
  changes
}
