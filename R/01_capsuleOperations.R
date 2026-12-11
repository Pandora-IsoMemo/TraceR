# Capsule operations used by the standalone app (internal): rename, collapse and deletion.

# Renames a capsule and returns the updated network with its new path.
.tracer_plan_capsule_rename <- function(network, path, new_id) {
  renamed <- rename_tracer_capsule(network, path, new_id)
  new_path <- .tracer_network_join(.tracer_network_parent_path(path), .tracer_nfc(new_id))
  list(
    network = renamed,
    path = new_path,
    updated_edges = .tracer_network_edge_id_changes(
      network, renamed,
      stats::setNames(.tracer_network_data(renamed)$ID, .tracer_network_data(network)$ID)
    )
  )
}

# Keeps a displayed operation report attached to a renamed capsule subtree.
.tracer_rebase_feedback_path <- function(feedback, old_path, new_path) {
  if (is.null(feedback)) return(feedback)
  current <- feedback$parent_path
  if (identical(current, old_path) || startsWith(current, paste0(old_path, "."))) {
    feedback$parent_path <- paste0(new_path, substring(current, nchar(old_path) + 1L))
  }
  feedback
}

# Collapses a capsule; unexpected errors become a failed result instead of aborting.
.tracer_run_collapse <- function(network, path) {
  result <- tryCatch(collapse_tracer_capsule(network, path), error = identity)
  if (inherits(result, "error")) result <- .tracer_collapse_failure_result(path, result)
  list(result = result, parent = .tracer_network_parent_path(path))
}

# Applies a previously confirmed capsule deletion if the network is unchanged since the plan.
.tracer_apply_capsule_deletion <- function(network, pending) {
  if (!tracer_network_data_identical(network, pending$network)) {
    return(list(ok = FALSE, message = "Review the deletion consequences again."))
  }
  list(
    ok = TRUE,
    network = remove_tracer_element(network, pending$plan$id),
    parent = .tracer_network_parent_path(pending$plan$id)
  )
}
