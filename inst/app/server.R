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

  output$operation_feedback <- renderUI(TraceR:::.tracer_operation_feedback_ui(operation_feedback()))

  save_network_table <- function() {
    check <- TraceR:::.tracer_save_check(working_network())
    if (!check$ok) {
      show_messages("Cannot save invalid network", check$errors, "error")
      return(FALSE)
    }
    saved_network(working_network())
    if (length(check$warnings) > 0L) {
      show_messages(
        "Network saved with unresolved references",
        c("Unresolved references:", check$warnings),
        "warning"
      )
    } else {
      show_messages("Network saved", "Saved for this session.", "success")
    }
    TRUE
  }

  reset_network_table <- function() {
    restored <- saved_network()
    working_network(restored)
    selected_path(TraceR:::.tracer_reset_target(restored, selected_path()))
    operation_feedback(NULL)
    invisible(TRUE)
  }

  select_path <- function(path) {
    if (!path %in% tracer_network_paths(working_network())) {
      stop("The selected capsule no longer exists.", call. = FALSE)
    }
    selected_path(path)
  }

  apply_replacement <- function(replacement) {
    working_network(replacement$network)
    selected_path(TraceR:::.tracer_replacement_path(replacement))
    operation_feedback(NULL)
    table_module$scroll_to_top()
    if (!is.null(replacement$inputs)) inputs_to_restore(replacement$inputs)
    summary <- TraceR:::.tracer_replacement_summary(replacement)
    if (!is.null(summary)) show_messages("Import complete", summary$messages, summary$type)
    pending_replacement(NULL)
  }

  request_replacement <- function(network, source, ..., always_confirm = FALSE) {
    plan <- TraceR:::.tracer_plan_replacement(
      network, working_network(), source, ...,
      unsaved = unsaved_changes(), always_confirm = always_confirm
    )
    if (!plan$ok) {
      show_messages("Could not install network", plan$errors, "error")
      return(invisible(NULL))
    }
    replacement <- plan$replacement
    if (!plan$confirm) {
      apply_replacement(replacement)
      return(invisible(NULL))
    }
    pending_replacement(replacement)
    showModal(TraceR:::.tracer_confirm_modal(
      if (isTRUE(unsaved_changes())) "Replace unsaved network?" else "Confirm network import",
      tags$p("The working network will be replaced."),
      if (length(replacement$notices) > 0L) tags$ul(lapply(replacement$notices, tags$li)),
      if (length(replacement$warnings) > 0L) tags$ul(lapply(replacement$warnings, tags$li)),
      cancel_id = "cancel_table_replacement",
      confirm_id = "confirm_table_replacement",
      confirm_label = "Replace network"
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
    archive_path <- TraceR:::.tracer_first_upload_path(sidebar$network_zip_file())
    if (is.null(archive_path)) {
      show_messages("Network import failed", "Choose a ZIP archive first.", "warning")
      return()
    }
    tryCatch({
      network <- tracer_network_from_zip(archive_path)
      request_replacement(network, source = "network_zip")
    }, error = function(error) {
      show_messages("Network import failed", conditionMessage(error), "error")
    })
  }, ignoreInit = TRUE)

  observeEvent(sidebar$import_network_as_capsule(), {
    archive_path <- TraceR:::.tracer_first_upload_path(sidebar$network_zip_file())
    if (is.null(archive_path)) {
      show_messages("Capsule import failed", "Choose a ZIP archive first.", "warning")
      return()
    }
    tryCatch({
      working_network(TraceR:::.tracer_import_zip_as_capsule(
        working_network(), selected_path(), sidebar$import_capsule_id(), archive_path
      ))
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
    showModal(TraceR:::.tracer_confirm_modal(
      "Discard unsaved changes?",
      tags$p("The complete working network will be restored from its last Save."),
      cancel_id = "cancel_table_reset",
      confirm_id = "confirm_table_reset",
      confirm_label = "Reset"
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_table_reset, {
    removeModal()
    reset_network_table()
    table_module$scroll_to_top()
  }, ignoreInit = TRUE)
  observeEvent(input$cancel_table_reset, removeModal(), ignoreInit = TRUE)

  take_pending_navigation <- function() {
    path <- pending_navigation()
    removeModal()
    pending_navigation(NULL)
    path
  }

  navigate_if_exists <- function(path, message) {
    if (!is.null(path) && path %in% tracer_network_paths(working_network())) {
      select_path(path)
    } else {
      show_messages("Navigation cancelled", message, "warning")
    }
  }

  observeEvent(input$save_navigation, {
    path <- take_pending_navigation()
    if (is.null(path) || !isTRUE(save_network_table())) return()
    navigate_if_exists(path, "The target capsule no longer exists.")
  }, ignoreInit = TRUE)

  observeEvent(input$discard_navigation, {
    path <- take_pending_navigation()
    reset_network_table()
    navigate_if_exists(path, "The target capsule no longer exists after Reset.")
  }, ignoreInit = TRUE)

  observeEvent(input$keep_navigation, {
    navigate_if_exists(take_pending_navigation(), "The target capsule no longer exists.")
  }, ignoreInit = TRUE)

  observeEvent(input$cancel_navigation, take_pending_navigation(), ignoreInit = TRUE)

  observeEvent(sidebar$add_capsule(), {
    id <- sidebar$new_capsule_id()
    tryCatch({
      working_network(add_tracer_capsule(working_network(), selected_path(), id))
      TraceR:::.tracer_notify_underscore_id(id)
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
    tryCatch({
      renamed <- TraceR:::.tracer_plan_capsule_rename(working_network(), path, new_id)
      operation_feedback(
        TraceR:::.tracer_rebase_feedback_path(operation_feedback(), path, renamed$path)
      )
      working_network(renamed$network)
      select_path(renamed$path)
      TraceR:::.tracer_notify_underscore_id(new_id)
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
    showModal(TraceR:::.tracer_confirm_modal(
      paste("Collapse capsule", path, "?"),
      tags$p("Direct contents will be promoted using underscore notation."),
      tags$p("Edges directly connected to the capsule will be removed; no replacement edges will be created."),
      tags$p("Changes remain unsaved until Save."),
      cancel_id = "cancel_capsule_collapse",
      confirm_id = "confirm_capsule_collapse",
      confirm_label = "Collapse capsule"
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_capsule_collapse, {
    path <- pending_capsule_collapse()
    pending_capsule_collapse(NULL)
    removeModal()
    if (is.null(path)) return()
    collapse <- TraceR:::.tracer_run_collapse(working_network(), path)
    if (isTRUE(collapse$result$success)) {
      working_network(collapse$result$network)
      select_path(collapse$parent)
    }
    operation_feedback(list(
      result = collapse$result, path_label = path, parent_path = collapse$parent, saved = FALSE
    ))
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
      showModal(TraceR:::.tracer_confirm_modal(
        "Delete capsule subtree?",
        tags$p("The following elements and descendants will be deleted:"),
        tags$ul(lapply(plan$deleted_ids, tags$li)),
        tags$p(paste(nrow(plan$removed_edges), "affected edges will also be removed:")),
        if (nrow(plan$removed_edges) > 0L) tags$ul(lapply(plan$removed_edges$id, tags$li)),
        cancel_id = "cancel_capsule_deletion",
        confirm_id = "confirm_capsule_deletion",
        confirm_label = "Delete subtree"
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
    deletion <- TraceR:::.tracer_apply_capsule_deletion(working_network(), pending)
    if (!deletion$ok) {
      show_messages("Network changed", deletion$message, "warning")
      return()
    }
    working_network(deletion$network)
    select_path(deletion$parent)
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
      import <- TraceR:::.tracer_plan_level_import(
        working_network(), selected_path(), imported, public_key
      )
      replacement <- import$plan
      pending_replacement(import$replacement)
      showModal(TraceR:::.tracer_confirm_modal(
        "Replace selected hierarchy level?",
        tags$p("The selected level's contents and descendants will be replaced."),
        tags$p(paste(length(replacement$removed_ids), "existing elements will be removed:")),
        tags$ul(lapply(replacement$removed_ids, tags$li)),
        tags$p(paste(nrow(replacement$removed_edges), "affected edges will also be removed:")),
        if (nrow(replacement$removed_edges) > 0L) {
          tags$ul(lapply(replacement$removed_edges$id, tags$li))
        },
        if (length(replacement$warnings) > 0L) tags$ul(lapply(replacement$warnings, tags$li)),
        cancel_id = "cancel_table_replacement",
        confirm_id = "confirm_table_replacement",
        confirm_label = "Replace level"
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
    plan <- TraceR:::.tracer_plan_session_restore(session_bundle)
    if (!identical(plan$status, "ok")) {
      show_messages(
        if (identical(plan$status, "invalid")) "Invalid session network" else "Unsupported session",
        plan$message,
        if (identical(plan$status, "invalid")) "error" else "warning"
      )
      return()
    }
    request_replacement(
      plan$network,
      source = "session",
      notices = plan$notices,
      warnings = plan$warnings,
      inputs = plan$inputs,
      selected = plan$selected
    )
  })
})
