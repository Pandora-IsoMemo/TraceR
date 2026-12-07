#' Network import module server
#'
#' Handles every way a network enters the app: ZIP archives (as a whole network
#' or as a capsule), selected-level table JSON, uploaded sessions, and the
#' example and empty networks. Replacements are confirmed before they are applied.
#'
#' @param id Module ID
#' @param working_network Reactive value holding the working `tracer_network`
#' @param selected_path Reactive value holding the selected capsule path
#' @param unsaved_changes Reactive logical indicating unsaved edits
#' @param install Function `(network, path)` installing a replacement network
#' @param sidebar Sidebar module result providing the import action reactives
#' @param table_import Reactive holding the uploaded table JSON from the table module
#' @param public_key Public key for verifying signed JSON, or `NULL`
#' @return A list with the reactive `inputs_to_restore`.
#' @export
mod_import_server <- function(
  id,
  working_network,
  selected_path,
  unsaved_changes,
  install,
  sidebar,
  table_import,
  public_key
) {
  moduleServer(id, function(input, output, session) {
    pending_replacement <- reactiveVal(NULL)
    restore_values <- reactiveVal(NULL)
    restore_count <- reactiveVal(0L)
    # A counter makes identical consecutive session inputs still trigger a restore
    inputs_to_restore <- reactive({
      restore_count()
      restore_values()
    })

    apply_replacement <- function(replacement) {
      install(replacement$network, .tracer_replacement_path(replacement))
      if (!is.null(replacement$inputs)) {
        restore_values(replacement$inputs)
        restore_count(restore_count() + 1L)
      }
      summary <- .tracer_replacement_summary(replacement)
      if (!is.null(summary)) .tracer_show_messages("Import complete", summary$messages, summary$type)
      pending_replacement(NULL)
    }

    request_replacement <- function(network, source, ...) {
      plan <- .tracer_plan_replacement(
        network, working_network(), source, ..., unsaved = unsaved_changes()
      )
      if (!plan$ok) {
        .tracer_show_messages("Could not install network", plan$errors, "error")
        return(invisible(NULL))
      }
      replacement <- plan$replacement
      if (!plan$confirm) {
        apply_replacement(replacement)
        return(invisible(NULL))
      }
      pending_replacement(replacement)
      showModal(.tracer_confirm_modal(
        if (isTRUE(unsaved_changes())) "Replace unsaved network?" else "Confirm network import",
        tags$p("The working network will be replaced."),
        if (length(replacement$notices) > 0L) tags$ul(lapply(replacement$notices, tags$li)),
        if (length(replacement$warnings) > 0L) tags$ul(lapply(replacement$warnings, tags$li)),
        cancel_id = session$ns("cancel_table_replacement"),
        confirm_id = session$ns("confirm_table_replacement"),
        confirm_label = "Replace network"
      ))
      invisible(NULL)
    }

    observeEvent(input$confirm_table_replacement, {
      replacement <- pending_replacement()
      removeModal()
      if (!is.null(replacement)) apply_replacement(replacement)
    }, ignoreInit = TRUE)
    observeEvent(input$cancel_table_replacement, {
      pending_replacement(NULL)
      removeModal()
    }, ignoreInit = TRUE)

    observeEvent(sidebar$import_network(), {
      archive_path <- .tracer_first_upload_path(sidebar$network_zip_file())
      if (is.null(archive_path)) {
        .tracer_show_messages("Network import failed", "Choose a ZIP archive first.", "warning")
        return()
      }
      tryCatch(
        request_replacement(tracer_network_from_zip(archive_path), source = "network_zip"),
        error = function(error) {
          .tracer_show_messages("Network import failed", conditionMessage(error), "error")
        }
      )
    }, ignoreInit = TRUE)

    observeEvent(sidebar$import_network_as_capsule(), {
      archive_path <- .tracer_first_upload_path(sidebar$network_zip_file())
      if (is.null(archive_path)) {
        .tracer_show_messages("Capsule import failed", "Choose a ZIP archive first.", "warning")
        return()
      }
      tryCatch({
        working_network(.tracer_import_zip_as_capsule(
          working_network(), selected_path(), sidebar$import_capsule_id(), archive_path
        ))
        .tracer_show_messages(
          "Network imported as capsule", "The imported hierarchy is now a child capsule.", "success"
        )
      }, error = function(error) {
        .tracer_show_messages("Capsule import failed", conditionMessage(error), "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(table_import(), {
      uploaded <- table_import()$data
      req(length(uploaded) > 0L)
      tryCatch({
        import <- .tracer_plan_level_import(
          working_network(), selected_path(), uploaded[[1L]], public_key
        )
        plan <- import$plan
        pending_replacement(import$replacement)
        showModal(.tracer_confirm_modal(
          "Replace selected hierarchy level?",
          tags$p("The selected level's contents and descendants will be replaced."),
          tags$p(paste(length(plan$removed_ids), "existing elements will be removed:")),
          tags$ul(lapply(plan$removed_ids, tags$li)),
          tags$p(paste(nrow(plan$removed_edges), "affected edges will also be removed:")),
          if (nrow(plan$removed_edges) > 0L) tags$ul(lapply(plan$removed_edges$id, tags$li)),
          if (length(plan$warnings) > 0L) tags$ul(lapply(plan$warnings, tags$li)),
          cancel_id = session$ns("cancel_table_replacement"),
          confirm_id = session$ns("confirm_table_replacement"),
          confirm_label = "Replace level"
        ))
      }, error = function(error) {
        .tracer_show_messages("Network table import failed", conditionMessage(error), "error")
      })
    })

    observeEvent(sidebar$generate_example(), {
      request_replacement(createExampleTracerNetwork(), source = "example")
    }, ignoreInit = TRUE)
    observeEvent(sidebar$empty_network(), {
      request_replacement(new_tracer_network(), source = "empty")
    }, ignoreInit = TRUE)

    observeEvent(sidebar$uploaded_session(), {
      uploaded <- sidebar$uploaded_session()
      req(length(uploaded) > 0L)
      plan <- .tracer_plan_session_restore(uploaded[[1L]])
      if (!identical(plan$status, "ok")) {
        invalid <- identical(plan$status, "invalid")
        .tracer_show_messages(
          if (invalid) "Invalid session network" else "Unsupported session",
          plan$message,
          if (invalid) "error" else "warning"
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

    list(inputs_to_restore = inputs_to_restore)
  })
}
