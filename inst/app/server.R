library(TraceR)

shinyServer(function(input, output, session) {
  initial_network <- new_tracer_network()
  working_network <- reactiveVal(initial_network)
  saved_network <- reactiveVal(initial_network)
  selected_path <- reactiveVal("Root")
  unsaved_changes <- reactive({
    !tracer_network_data_identical(working_network(), saved_network())
  })
  pending_replacement <- reactiveVal(NULL)
  pending_navigation <- reactiveVal(NULL)
  pending_capsule_deletion <- reactiveVal(NULL)
  pending_capsule_collapse <- reactiveVal(NULL)
  operation_feedback <- reactiveVal(NULL)
  inputs_to_restore <- reactiveVal(NULL)

  if (!is.na(Sys.getenv("RUNNING_IN_DOCKER", unset = NA))) {
    path_private <- "/app/inst/app/private_key.pem"
    path_public <- "/app/inst/app/public_key.pem"
  } else {
    path_private <- system.file("app/private_key.pem", package = "TraceR")
    path_public <- system.file("app/public_key.pem", package = "TraceR")
  }
  private_key <- if (file.exists(path_private)) openssl::read_key(path_private) else NULL
  public_key <- if (file.exists(path_public)) openssl::read_pubkey(path_public) else NULL

  sidebar <- mod_sidebar_server(
    "sidebar",
    root_inputs = input,
    unsaved_changes = unsaved_changes,
    current_network = reactive(working_network()),
    selected_path = reactive(selected_path())
  )
  table_module <- mod_table_server(
    "table",
    current_network = working_network,
    selected_path = reactive(selected_path()),
    private_key = private_key
  )

  show_messages <- function(title, messages, type) {
    shinyalert::shinyalert(
      title = title,
      text = paste(messages, collapse = "\n"),
      type = type
    )
  }

  report_table <- function(data, columns) {
    if (is.null(data) || nrow(data) == 0L) return(NULL)
    tags$table(
      class = "table table-condensed table-striped",
      tags$thead(tags$tr(lapply(unname(columns), tags$th))),
      tags$tbody(lapply(seq_len(nrow(data)), function(row) {
        tags$tr(lapply(names(columns), function(field) tags$td(data[[field]][row])))
      }))
    )
  }

  output$operation_feedback <- renderUI({
    feedback <- operation_feedback()
    if (is.null(feedback)) return(NULL)
    result <- feedback$result
    title <- if (isTRUE(result$success)) {
      paste0("Capsule ", feedback$path_label, " collapsed")
    } else {
      paste0("Could not collapse capsule ", feedback$path_label)
    }
    summary <- if (isTRUE(result$success)) {
      counts <- result$summary
      tags$ul(
        tags$li(paste(counts$promoted_nodes, "nodes promoted")),
        tags$li(paste(counts$promoted_internal_edges, "internal edges promoted")),
        tags$li(paste(counts$promoted_capsules, "nested capsules promoted")),
        tags$li(paste(counts$removed_edges, "edges removed")),
        tags$li("No replacement edges were created.")
      )
    } else {
      tags$p("No changes have been made to the network.")
    }
    details <- list()
    if (!isTRUE(result$success) && nrow(result$issues) > 0L) {
      details <- c(details, list(tags$ul(lapply(seq_len(nrow(result$issues)), function(row) {
        issue <- result$issues[row, ]
        tags$li(tags$strong(paste0(issue$path, " / ", issue$field, ": ")), issue$message)
      }))))
    }
    if (nrow(result$promoted_ids) > 0L) {
      details <- c(details, list(tags$details(
        tags$summary("Promoted IDs"),
        report_table(result$promoted_ids, c(old_id = "Original ID", new_id = "Promoted ID", type = "Type"))
      )))
    }
    if (nrow(result$updated_paths) > 0L) {
      details <- c(details, list(tags$details(
        tags$summary("Updated capsule paths"),
        report_table(result$updated_paths, c(old_path = "Original path", new_path = "New path"))
      )))
    }
    if (nrow(result$removed_edges) > 0L) {
      details <- c(details, list(tags$details(
        tags$summary(paste("Inspect all", nrow(result$removed_edges), "removed edges")),
        report_table(result$removed_edges, c(id = "Edge ID", from = "From", to = "To"))
      )))
    }
    tags$div(
      class = paste("alert", if (isTRUE(result$success)) "alert-info" else "alert-danger",
                    "operation-feedback"),
      role = if (isTRUE(result$success)) "status" else "alert",
      tags$div(
        class = "clearfix",
        actionButton("dismiss_operation_feedback", "Dismiss", class = "close"),
        tags$strong(title)
      ),
      if (isTRUE(result$success)) tags$p("Changes are unsaved until Save is selected."),
      summary,
      if (length(details) > 0L) tags$div(details)
    )
  })

  save_network_table <- function() {
    validation <- validate_tracer_network(working_network())
    if (nrow(validation$errors) > 0L) {
      show_messages("Cannot save invalid network", validation$errors$message, "error")
      return(FALSE)
    }
    saved_network(working_network())
    if (nrow(validation$warnings) > 0L) {
      show_messages(
        "Network saved with unresolved references",
        c("Unresolved references:", validation$warnings$message),
        "warning"
      )
    } else {
      show_messages("Network saved", "Saved for this session.", "success")
    }
    TRUE
  }

  reset_network_table <- function() {
    previous_path <- selected_path()
    restored <- saved_network()
    paths <- tracer_network_paths(restored)
    if (!previous_path %in% paths) {
      components <- strsplit(previous_path, ".", fixed = TRUE)[[1]]
      ancestors <- if (length(components) > 1L) {
        vapply(seq_len(length(components) - 1L), function(index) {
          paste(components[seq_len(index)], collapse = ".")
        }, character(1))
      } else {
        character()
      }
      valid_ancestors <- ancestors[ancestors %in% paths]
      previous_path <- if (length(valid_ancestors) > 0L) {
        valid_ancestors[[length(valid_ancestors)]]
      } else {
        "Root"
      }
    }
    working_network(restored)
    selected_path(previous_path)
    operation_feedback(NULL)
    invisible(TRUE)
  }

  select_path <- function(path) {
    if (!path %in% tracer_network_paths(working_network())) {
      stop("The selected capsule no longer exists.", call. = FALSE)
    }
    selected_path(path)
  }

  parent_capsule_path <- function(path) {
    components <- strsplit(path, ".", fixed = TRUE)[[1]]
    if (length(components) <= 2L) "Root" else paste(components[-length(components)], collapse = ".")
  }

  network_zip_upload_path <- function(uploaded) {
    if (!is.list(uploaded) || is.null(uploaded$datapath) ||
        length(uploaded$datapath) == 0L || is.na(uploaded$datapath[[1L]])) {
      return(NULL)
    }
    uploaded$datapath[[1L]]
  }

  apply_replacement <- function(replacement) {
    working_network(replacement$network)
    requested_path <- replacement$selected_path
    if (is.null(requested_path) || !requested_path %in% tracer_network_paths(replacement$network)) {
      requested_path <- "Root"
    }
    selected_path(requested_path)
    operation_feedback(NULL)
    table_module$scroll_to_top()
    if (!is.null(replacement$inputs)) inputs_to_restore(replacement$inputs)
    messages <- replacement$notices
    if (identical(replacement$source, "network_zip")) {
      messages <- c(messages, "Whole network imported from ZIP.")
    } else if (identical(replacement$source, "unsigned_json")) {
      messages <- c(messages, "Selected-level JSON imported. Its authenticity was not verified.")
    } else if (identical(replacement$source, "signed_json")) {
      messages <- c(messages, "Signed JSON imported and its RSA-SHA256 signature verified.")
    }
    if (length(replacement$warnings) > 0L) {
      messages <- c(messages, "Unresolved references:", replacement$warnings)
    }
    if (length(messages) > 0L) {
      show_messages("Import complete", messages,
                    if (length(replacement$warnings) > 0L) "warning" else "success")
    }
    pending_replacement(NULL)
  }

  request_replacement <- function(
    network,
    source,
    notices = character(),
    warnings = character(),
    inputs = NULL,
    selected = "Root",
    always_confirm = FALSE
  ) {
    validation <- validate_tracer_network(network)
    if (nrow(validation$errors) > 0L && !identical(source, "session")) {
      show_messages("Could not install network", validation$errors$message, "error")
      return(invisible(NULL))
    }
    warnings <- unique(c(warnings, validation$warnings$message))
    schema_changed <- !identical(
      names(network$data),
      names(working_network()$data)
    )
    if (schema_changed) {
      notices <- c(
        notices,
        paste0(
          "The network-wide optional columns will change to: ",
          paste(setdiff(names(network$data), TraceR:::.tracer_table_required_columns),
                collapse = ", "),
          "."
        )
      )
    }
    replacement <- list(
      network = network,
      source = source,
      notices = notices,
      warnings = warnings,
      inputs = inputs,
      selected_path = selected
    )
    if (!isTRUE(unsaved_changes()) && !schema_changed && !always_confirm) {
      apply_replacement(replacement)
      return(invisible(NULL))
    }
    pending_replacement(replacement)
    showModal(modalDialog(
      title = if (isTRUE(unsaved_changes())) "Replace unsaved network?" else "Confirm network import",
      tags$p("The working network will be replaced."),
      if (length(notices) > 0L) tags$ul(lapply(notices, tags$li)),
      if (length(warnings) > 0L) tags$ul(lapply(warnings, tags$li)),
      footer = tagList(
        actionButton("cancel_table_replacement", "Cancel"),
        actionButton("confirm_table_replacement", "Replace network", class = "btn-warning")
      ),
      easyClose = FALSE
    ))
    invisible(NULL)
  }

  navigate_to <- function(path) {
    if (identical(path, selected_path())) return(invisible(NULL))
    if (!isTRUE(unsaved_changes())) {
      select_path(path)
      return(invisible(NULL))
    }
    pending_navigation(path)
    showModal(modalDialog(
      title = "Unsaved changes",
      tags$p(
        "Save or Reset the working network, or navigate and keep the unsaved edits ",
        "(for example, to repair invalid content in another level)."
      ),
      footer = tagList(
        actionButton("cancel_navigation", "Cancel"),
        actionButton("keep_navigation", "Navigate, keep edits"),
        actionButton("discard_navigation", "Reset and navigate", class = "btn-warning"),
        actionButton("save_navigation", "Save and navigate", class = "btn-primary")
      ),
      easyClose = FALSE
    ))
    invisible(NULL)
  }

  observeEvent(input$dismiss_operation_feedback, operation_feedback(NULL), ignoreInit = TRUE)

  observeEvent(sidebar$import_network(), {
    archive_path <- network_zip_upload_path(sidebar$network_zip_file())
    if (is.null(archive_path)) {
      show_messages("Network import failed", "Choose a ZIP archive first.", "warning")
      return()
    }
    tryCatch({
      network <- tracer_network_from_zip(archive_path)
      request_replacement(
        network,
        source = "network_zip",
        always_confirm = FALSE
      )
    }, error = function(error) {
      show_messages("Network import failed", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(sidebar$import_network_as_capsule(), {
    archive_path <- network_zip_upload_path(sidebar$network_zip_file())
    if (is.null(archive_path)) {
      show_messages("Capsule import failed", "Choose a ZIP archive first.", "warning")
      return()
    }
    tryCatch({
      imported <- tracer_network_from_zip(archive_path)
      updated <- import_tracer_network_as_capsule(
        working_network(),
        selected_path(),
        sidebar$import_capsule_id(),
        imported
      )
      current_schema <- names(working_network()$data)
      if (!identical(names(updated$data), current_schema)) {
        stop("Imported network optional column names must match the destination network.")
      }
      working_network(updated)
      show_messages("Network imported as capsule", "The imported hierarchy is now a child capsule.", "success")
    }, error = function(error) {
      show_messages("Capsule import failed", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(sidebar$capsule_selection(), {
    path <- sidebar$capsule_selection()
    if (is.null(path)) return()
    navigate_to(path)
  }, ignoreInit = TRUE)

  observeEvent(sidebar$save_table(), save_network_table(), ignoreInit = TRUE)

  observeEvent(sidebar$reset_table(), {
    if (!isTRUE(unsaved_changes())) return()
    showModal(modalDialog(
      title = "Discard unsaved changes?",
      tags$p("The complete working network will be restored from its last Save."),
      footer = tagList(
        actionButton("cancel_table_reset", "Cancel"),
        actionButton("confirm_table_reset", "Reset", class = "btn-warning")
      ),
      easyClose = FALSE
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_table_reset, {
    removeModal()
    reset_network_table()
    table_module$scroll_to_top()
  }, ignoreInit = TRUE)
  observeEvent(input$cancel_table_reset, removeModal(), ignoreInit = TRUE)

  observeEvent(input$save_navigation, {
    path <- pending_navigation()
    removeModal()
    pending_navigation(NULL)
    if (is.null(path) || !isTRUE(save_network_table())) return()
    if (!path %in% tracer_network_paths(working_network())) {
      show_messages("Navigation cancelled", "The target capsule no longer exists.", "warning")
      return()
    }
    select_path(path)
  }, ignoreInit = TRUE)

  observeEvent(input$discard_navigation, {
    path <- pending_navigation()
    removeModal()
    pending_navigation(NULL)
    reset_network_table()
    if (!is.null(path) && path %in% tracer_network_paths(working_network())) {
      select_path(path)
    } else {
      show_messages("Navigation cancelled", "The target capsule no longer exists after Reset.", "warning")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$keep_navigation, {
    path <- pending_navigation()
    removeModal()
    pending_navigation(NULL)
    if (!is.null(path) && path %in% tracer_network_paths(working_network())) {
      select_path(path)
    } else {
      show_messages("Navigation cancelled", "The target capsule no longer exists.", "warning")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$cancel_navigation, {
    pending_navigation(NULL)
    removeModal()
  }, ignoreInit = TRUE)

  observeEvent(sidebar$add_capsule(), {
    id <- sidebar$new_capsule_id()
    tryCatch({
      working_network(add_tracer_capsule(working_network(), selected_path(), id))
      if (grepl("_", id, fixed = TRUE)) {
        showNotification(
          "A single underscore is allowed and is also used in IDs generated by capsule collapsing.",
          type = "warning"
        )
      }
    }, error = function(error) {
      show_messages("Could not add capsule", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(sidebar$rename_capsule(), {
    path <- selected_path()
    if (identical(path, "Root")) {
      show_messages("Select a capsule", "The root cannot be renamed.", "warning")
      return()
    }
    new_id <- sidebar$rename_capsule_id()
    new_path <- paste0(parent_capsule_path(path), ".", TraceR:::.tracer_nfc(new_id))
    tryCatch({
      updated <- rename_tracer_capsule(working_network(), path, new_id)
      current_feedback <- operation_feedback()
      if (!is.null(current_feedback) &&
          (identical(current_feedback$parent_path, path) ||
           startsWith(current_feedback$parent_path, paste0(path, ".")))) {
        suffix <- substring(current_feedback$parent_path, nchar(path) + 1L)
        current_feedback$parent_path <- paste0(new_path, suffix)
        operation_feedback(current_feedback)
      }
      working_network(updated)
      select_path(new_path)
      if (grepl("_", new_id, fixed = TRUE)) {
        showNotification(
          "A single underscore is allowed and is also used in IDs generated by capsule collapsing.",
          type = "warning"
        )
      }
    }, error = function(error) {
      show_messages("Could not rename capsule", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(sidebar$collapse_capsule(), {
    path <- selected_path()
    if (identical(path, "Root")) {
      show_messages("Select a capsule", "The root cannot be collapsed.", "warning")
      return()
    }
    pending_capsule_collapse(path)
    showModal(modalDialog(
      title = paste("Collapse capsule", path, "?"),
      tags$p("Direct contents will be promoted using underscore notation."),
      tags$p("Edges directly connected to the capsule will be removed; no replacement edges will be created."),
      tags$p("Changes remain unsaved until Save."),
      footer = tagList(
        actionButton("cancel_capsule_collapse", "Cancel"),
        actionButton("confirm_capsule_collapse", "Collapse capsule", class = "btn-warning")
      ),
      easyClose = FALSE
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_capsule_collapse, {
    path <- pending_capsule_collapse()
    pending_capsule_collapse(NULL)
    removeModal()
    if (is.null(path)) return()
    parent <- parent_capsule_path(path)
    result <- tryCatch(collapse_tracer_capsule(working_network(), path), error = identity)
    if (inherits(result, "error")) {
      result <- c(
        list(
          success = FALSE, network = NULL,
          issues = TraceR:::.tracer_network_issue(
            path, NA_integer_, "operation", conditionMessage(result)
          ),
          path = path
        ),
        TraceR:::.tracer_collapse_empty_report()
      )
    }
    if (isTRUE(result$success)) {
      working_network(result$network)
      select_path(parent)
    }
    operation_feedback(list(result = result, path_label = path, parent_path = parent, saved = FALSE))
  }, ignoreInit = TRUE)

  observeEvent(input$cancel_capsule_collapse, {
    pending_capsule_collapse(NULL)
    removeModal()
  }, ignoreInit = TRUE)

  observeEvent(sidebar$delete_capsule(), {
    path <- selected_path()
    if (identical(path, "Root")) {
      show_messages("Select a capsule", "The root cannot be deleted.", "warning")
      return()
    }
    tryCatch({
      plan <- tracer_network_delete_plan(working_network(), path)
      pending_capsule_deletion(list(network = working_network(), plan = plan))
      showModal(modalDialog(
        title = "Delete capsule subtree?",
        tags$p("The following elements and descendants will be deleted:"),
        tags$ul(lapply(plan$deleted_ids, tags$li)),
        tags$p(paste(nrow(plan$removed_edges), "affected edges will also be removed:")),
        if (nrow(plan$removed_edges) > 0L) tags$ul(lapply(plan$removed_edges$id, tags$li)),
        footer = tagList(
          actionButton("cancel_capsule_deletion", "Cancel"),
          actionButton("confirm_capsule_deletion", "Delete subtree", class = "btn-warning")
        ),
        easyClose = FALSE
      ))
    }, error = function(error) {
      show_messages("Could not prepare capsule deletion", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_capsule_deletion, {
    pending <- pending_capsule_deletion()
    pending_capsule_deletion(NULL)
    removeModal()
    if (is.null(pending)) return()
    if (!tracer_network_data_identical(working_network(), pending$network)) {
      show_messages("Network changed", "Review the deletion consequences again.", "warning")
      return()
    }
    parent <- parent_capsule_path(pending$plan$id)
    working_network(remove_tracer_element(working_network(), pending$plan$id))
    select_path(parent)
  }, ignoreInit = TRUE)

  observeEvent(input$cancel_capsule_deletion, {
    pending_capsule_deletion(NULL)
    removeModal()
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_table_replacement, {
    replacement <- pending_replacement()
    removeModal()
    if (!is.null(replacement)) apply_replacement(replacement)
  }, ignoreInit = TRUE)
  observeEvent(input$cancel_table_replacement, {
    pending_replacement(NULL)
    removeModal()
  }, ignoreInit = TRUE)

  observeEvent(table_module$table_import(), {
    uploaded <- table_module$table_import()$data
    req(length(uploaded) > 0L)
    imported <- uploaded[[1L]]
    tryCatch({
      if (is.list(imported) && any(c("nodes_df", "edges_df") %in% names(imported))) {
        stop("Legacy graph JSON is not supported. Import a tracer_table JSON file.", call. = FALSE)
      }
      if (is.list(imported) && !identical(imported$format, "tracer_table_signed") &&
          any(c("signature", "algorithm") %in% names(imported))) {
        stop("Signed table JSON must use the tracer_table_signed envelope.", call. = FALSE)
      }
      signed <- is.list(imported) && identical(imported$format, "tracer_table_signed")
      table <- if (signed) {
        tracer_table_from_signed_json(imported, public_key)
      } else {
        tracer_table_from_json(imported)
      }
      replacement <- replace_tracer_network_level(working_network(), selected_path(), table)
      pending_replacement(list(
        network = replacement$network,
        source = if (signed) "signed_json" else "unsigned_json",
        notices = c(
          paste(length(replacement$removed_ids), "existing elements will be removed."),
          paste(nrow(replacement$removed_edges), "affected edges will also be removed.")
        ),
        warnings = replacement$warnings,
        inputs = NULL,
        selected_path = selected_path()
      ))
      showModal(modalDialog(
        title = "Replace selected hierarchy level?",
        tags$p(paste("The selected level's contents and descendants will be replaced.")),
        tags$p(paste(length(replacement$removed_ids), "existing elements will be removed:")),
        tags$ul(lapply(replacement$removed_ids, tags$li)),
        tags$p(paste(nrow(replacement$removed_edges), "affected edges will also be removed:")),
        if (nrow(replacement$removed_edges) > 0L) {
          tags$ul(lapply(replacement$removed_edges$id, tags$li))
        },
        if (length(replacement$warnings) > 0L) tags$ul(lapply(replacement$warnings, tags$li)),
        footer = tagList(
          actionButton("cancel_table_replacement", "Cancel"),
          actionButton("confirm_table_replacement", "Replace level", class = "btn-warning")
        ),
        easyClose = FALSE
      ))
    }, error = function(error) {
      show_messages("Network table import failed", conditionMessage(error), "error")
    })
  })

  observeEvent(sidebar$generate_example(), {
    request_replacement(createExampleTracerNetwork(), source = "example")
  }, ignoreInit = TRUE)
  observeEvent(sidebar$empty_network(), {
    request_replacement(new_tracer_network(), source = "empty")
  }, ignoreInit = TRUE)

  mod_network_server(
    "network",
    current_table = reactive(get_tracer_table(working_network(), selected_path()))
  )
  updateInput(
    input, output, session,
    uploaded_inputs = reactive(inputs_to_restore())
  )

  observeEvent(sidebar$uploaded_session(), {
    uploaded <- sidebar$uploaded_session()
    req(length(uploaded) > 0L)
    session_bundle <- uploaded[[1L]]
    session_data <- session_bundle[["data"]]
    imported_network <- if (is.list(session_data)) session_data[["tracer_network"]] else NULL
    if (is.null(imported_network) && is.list(session_data) &&
        inherits(session_data[["tracer_table"]], "tracer_table")) {
      imported_network <- tryCatch(
        new_tracer_network(session_data[["tracer_table"]]$data),
        error = function(error) error
      )
      if (inherits(imported_network, "error")) {
        show_messages("Invalid session table", conditionMessage(imported_network), "error")
        return()
      }
      session_data[["selected_path"]] <- "Root"
    }
    if (is.null(imported_network)) {
      show_messages("Unsupported session", "This session does not contain a TraceR network.", "warning")
      return()
    }
    restored <- tryCatch({
      if (!is.list(imported_network) ||
          !identical(names(imported_network), "data") ||
          !is.data.frame(imported_network$data)) {
        stop("The session must contain a canonical network-wide data table.")
      }
      network <- new_tracer_network(imported_network$data)
      path <- session_data[["selected_path"]]
      if (!is.character(path) || length(path) != 1L || is.na(path) ||
          !path %in% tracer_network_paths(network)) {
        stop("The session's selected_path does not identify a network level.")
      }
      list(network = network, path = path)
    }, error = function(error) error)
    if (inherits(restored, "error")) {
      show_messages("Invalid session network", conditionMessage(restored), "error")
      return()
    }
    session_inputs <- session_bundle[["inputs"]]
    validation <- validate_tracer_network(restored$network)
    request_replacement(
      restored$network,
      source = "session",
      notices = validation$errors$message,
      warnings = validation$warnings$message,
      inputs = if (is.null(session_inputs)) list() else session_inputs,
      selected = restored$path
    )
  })
})
