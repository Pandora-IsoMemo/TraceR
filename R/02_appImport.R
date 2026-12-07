# Helpers that read user uploads in the standalone TraceR app (internal).

#' Update input with uploaded input
#'
#' @param input shiny input
#' @param output shiny output
#' @param session shiny session
#' @param uploaded_inputs reactive, uploaded inputs
#'
#' @export
updateInput <- function(input, output, session, uploaded_inputs) {
  observe({
    logDebug("updateInput: Send uploaded_inputs")

    ## update inputs ----
    input_ids <- names(uploaded_inputs())
    input_ids <- input_ids[input_ids %in% names(input)]

    for (input_id in input_ids) {
      session$sendInputMessage(input_id, list(value = uploaded_inputs()[[input_id]]))
    }
  }) %>% bindEvent(uploaded_inputs())
}

.tracer_first_upload_path <- function(uploaded) {
  if (!is.list(uploaded) || is.null(uploaded$datapath) ||
      length(uploaded$datapath) == 0L || is.na(uploaded$datapath[[1L]])) {
    return(NULL)
  }
  uploaded$datapath[[1L]]
}

# Reads one uploaded table JSON (plain or signed) into a tracer_table.
.tracer_read_uploaded_table <- function(imported, public_key) {
  if (is.list(imported) && any(c("nodes_df", "edges_df") %in% names(imported))) {
    stop("Legacy graph JSON is not supported. Import a tracer_table JSON file.", call. = FALSE)
  }
  if (is.list(imported) && !identical(imported$format, "tracer_table_signed") &&
      any(c("signature", "algorithm") %in% names(imported))) {
    stop("Signed table JSON must use the tracer_table_signed envelope.", call. = FALSE)
  }
  signed <- is.list(imported) && identical(imported$format, "tracer_table_signed")
  list(
    table = if (signed) {
      tracer_table_from_signed_json(imported, public_key)
    } else {
      tracer_table_from_json(imported)
    },
    signed = signed
  )
}

# Extracts and validates the network stored in an uploaded session bundle.
# Returns NULL when the session holds no network; errors on malformed content.
.tracer_restore_session_network <- function(session_data) {
  imported <- if (is.list(session_data)) session_data[["tracer_network"]] else NULL
  path <- if (is.list(session_data)) session_data[["selected_path"]] else NULL
  if (is.null(imported) && is.list(session_data) &&
      inherits(session_data[["tracer_table"]], "tracer_table")) {
    imported <- list(data = session_data[["tracer_table"]]$data)
    path <- "Root"
  }
  if (is.null(imported)) return(NULL)
  if (!is.list(imported) || !identical(names(imported), "data") || !is.data.frame(imported$data)) {
    stop("The session must contain a canonical network-wide data table.")
  }
  network <- new_tracer_network(imported$data)
  paths <- tracer_network_paths(network)
  if (anyDuplicated(.tracer_id_key(paths))) {
    stop("The session contains duplicate capsule IDs; repair them before importing.", call. = FALSE)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !path %in% tracer_network_paths(network)) {
    stop("The session's selected_path does not identify a network level.")
  }
  list(network = network, path = path, validation = validate_tracer_network(network))
}

# Imports a ZIP network beneath a new capsule of the selected level.
.tracer_import_zip_as_capsule <- function(network, path, capsule_id, archive_path) {
  updated <- import_tracer_network_as_capsule(
    network, path, capsule_id, tracer_network_from_zip(archive_path)
  )
  if (!identical(names(updated$data), names(network$data))) {
    stop("Imported network optional column names must match the destination network.")
  }
  path_error <- .tracer_duplicate_capsule_path_error(updated)
  if (!is.null(path_error)) stop(path_error, call. = FALSE)
  updated
}

# Plans replacing the selected level with an uploaded table JSON.
.tracer_plan_level_import <- function(network, path, imported, public_key) {
  upload <- .tracer_read_uploaded_table(imported, public_key)
  validation <- validate_tracer_table(upload$table)
  if (nrow(validation$errors) > 0L) {
    stop(paste(validation$errors$message, collapse = "\n"), call. = FALSE)
  }
  plan <- replace_tracer_network_level(network, path, upload$table)
  path_error <- .tracer_duplicate_capsule_path_error(plan$network)
  if (!is.null(path_error)) stop(path_error, call. = FALSE)
  list(
    plan = plan,
    replacement = list(
      network = plan$network,
      source = if (upload$signed) "signed_json" else "unsigned_json",
      notices = c(
        paste(length(plan$removed_ids), "existing elements will be removed."),
        paste(nrow(plan$removed_edges), "affected edges will also be removed.")
      ),
      warnings = plan$warnings,
      inputs = NULL,
      selected_path = path
    )
  )
}

# Interprets an uploaded session bundle. `status` is "ok", "unsupported" or "invalid".
.tracer_plan_session_restore <- function(session_bundle) {
  restored <- tryCatch(
    .tracer_restore_session_network(session_bundle[["data"]]),
    error = function(error) error
  )
  if (is.null(restored)) {
    return(list(status = "unsupported", message = "This session does not contain a TraceR network."))
  }
  if (inherits(restored, "error")) {
    return(list(status = "invalid", message = conditionMessage(restored)))
  }
  inputs <- session_bundle[["inputs"]]
  list(
    status = "ok",
    network = restored$network,
    notices = restored$validation$errors$message,
    warnings = restored$validation$warnings$message,
    inputs = if (is.null(inputs)) list() else inputs,
    selected = restored$path
  )
}
