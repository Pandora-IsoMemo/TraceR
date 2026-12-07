# Decision logic for the working network of the standalone app (internal): save, reset and
# replacement planning. Shiny-free; inst/app/server.R only wires it to reactive state.

# Decides whether the working network may be saved.
.tracer_save_check <- function(network) {
  validation <- validate_tracer_network(network)
  list(
    ok = nrow(validation$errors) == 0L,
    errors = validation$errors$message,
    warnings = validation$warnings$message
  )
}

# Path to show after restoring `saved`: the selection or its nearest surviving ancestor.
.tracer_reset_target <- function(saved, selected_path) {
  .tracer_network_nearest_path(selected_path, tracer_network_paths(saved))
}

# Error message when capsule paths collide (case- and Unicode-insensitively), else NULL.
# Colliding paths make level navigation ambiguous, so such networks are never installed.
.tracer_duplicate_capsule_path_error <- function(network) {
  paths <- tracer_network_paths(network)
  keys <- .tracer_id_key(paths)
  duplicated_paths <- unique(paths[keys %in% keys[duplicated(keys)]])
  if (length(duplicated_paths) == 0L) return(NULL)
  paste0(
    "The network contains duplicate capsule paths; repair them before importing: ",
    paste(duplicated_paths, collapse = ", "), "."
  )
}

# Plans the installation of a whole network. `ok = FALSE` carries blocking errors;
# otherwise `confirm` says whether the user must confirm before it replaces the working network.
.tracer_plan_replacement <- function(
  network,
  current,
  source,
  notices = character(),
  warnings = character(),
  inputs = NULL,
  selected = .tracer_network_root,
  unsaved = FALSE,
  always_confirm = FALSE
) {
  path_error <- .tracer_duplicate_capsule_path_error(network)
  if (!is.null(path_error)) return(list(ok = FALSE, errors = path_error))
  validation <- validate_tracer_network(network)
  # Sessions may be restored with errors so the user can repair them.
  if (nrow(validation$errors) > 0L && !identical(source, "session")) {
    return(list(ok = FALSE, errors = validation$errors$message))
  }
  schema_changed <- !identical(names(network$data), names(current$data))
  if (schema_changed) {
    optional <- setdiff(names(network$data), .tracer_table_required_columns)
    notices <- c(
      notices,
      paste0("The network-wide optional columns will change to: ", paste(optional, collapse = ", "), ".")
    )
  }
  list(
    ok = TRUE,
    confirm = isTRUE(unsaved) || schema_changed || always_confirm,
    replacement = list(
      network = network,
      source = source,
      notices = notices,
      warnings = unique(c(warnings, validation$warnings$message)),
      inputs = inputs,
      selected_path = selected
    )
  )
}

# Path selected after a replacement is applied.
.tracer_replacement_path <- function(replacement) {
  path <- replacement$selected_path
  if (is.null(path) || !path %in% tracer_network_paths(replacement$network)) {
    return(.tracer_network_root)
  }
  path
}

# Completion message for an applied replacement, or NULL when there is nothing to report.
.tracer_replacement_summary <- function(replacement) {
  messages <- replacement$notices
  source_message <- switch(
    replacement$source,
    network_zip = "Whole network imported from ZIP.",
    unsigned_json = "Selected-level JSON imported. Its authenticity was not verified.",
    signed_json = "Signed JSON imported and its RSA-SHA256 signature verified.",
    NULL
  )
  messages <- c(messages, source_message)
  has_warnings <- length(replacement$warnings) > 0L
  if (has_warnings) messages <- c(messages, "Unresolved references:", replacement$warnings)
  if (length(messages) == 0L) return(NULL)
  list(messages = messages, type = if (has_warnings) "warning" else "success")
}
