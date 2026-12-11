#' Capsule operations module UI
#'
#' @param id Module ID
#' @return A placeholder for the operation report of the last capsule operation.
#' @export
mod_capsules_ui <- function(id) {
  uiOutput(NS(id, "operation_feedback"))
}

#' Capsule operations module server
#'
#' Handles adding, renaming, collapsing and deleting capsules, including the
#' confirmation dialogs and the report of the last operation.
#'
#' @param id Module ID
#' @param working_network Reactive value holding the working `tracer_network`
#' @param selected_path Reactive value holding the selected capsule path
#' @param select_path Function selecting an existing path
#' @param network_replaced Reactive counter that increases when the network is replaced
#' @param sidebar Sidebar module result providing the capsule action reactives
#' @return `NULL`, invisibly.
#' @export
mod_capsules_server <- function(
  id,
  working_network,
  selected_path,
  select_path,
  network_replaced,
  sidebar
) {
  moduleServer(id, function(input, output, session) {
    pending_collapse <- reactiveVal(NULL)
    pending_deletion <- reactiveVal(NULL)
    operation_feedback <- reactiveVal(NULL)

    output$operation_feedback <- renderUI(
      .tracer_operation_feedback_ui(operation_feedback(), dismiss_id = session$ns("dismiss_operation_feedback"))
    )
    observeEvent(input$dismiss_operation_feedback, operation_feedback(NULL), ignoreInit = TRUE)
    observeEvent(network_replaced(), operation_feedback(NULL), ignoreInit = TRUE)

    root_guard <- function(action) {
      if (!identical(selected_path(), .tracer_network_root)) return(FALSE)
      .tracer_show_messages("Select a capsule", paste0("The root cannot be ", action, "."), "warning")
      TRUE
    }

    observeEvent(sidebar$add_capsule(), {
      id <- sidebar$new_capsule_id()
      tryCatch({
        working_network(add_tracer_capsule(working_network(), selected_path(), id))
        .tracer_notify_underscore_id(id)
      }, error = function(error) {
        .tracer_show_messages("Could not add capsule", conditionMessage(error), "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(sidebar$rename_capsule(), {
      if (root_guard("renamed")) return()
      path <- selected_path()
      new_id <- sidebar$rename_capsule_id()
      tryCatch({
        renamed <- .tracer_plan_capsule_rename(working_network(), path, new_id)
        operation_feedback(.tracer_rebase_feedback_path(operation_feedback(), path, renamed$path))
        working_network(renamed$network)
        select_path(renamed$path)
        .tracer_notify_underscore_id(new_id)
        if (nrow(renamed$updated_edges) > 0L) {
          .tracer_show_messages(
            "Capsule renamed",
            c(
              paste(nrow(renamed$updated_edges), "edge IDs changed with the capsule hierarchy:"),
              paste0(renamed$updated_edges$old_id, " -> ", renamed$updated_edges$new_id)
            ),
            "success"
          )
        }
      }, error = function(error) {
        .tracer_show_messages("Could not rename capsule", conditionMessage(error), "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(sidebar$collapse_capsule(), {
      if (root_guard("collapsed")) return()
      path <- selected_path()
      pending_collapse(path)
      showModal(.tracer_confirm_modal(
        paste("Collapse capsule", path, "?"),
        tags$p("Direct contents will be promoted using underscore notation."),
        tags$p("Edges directly connected to the capsule will be removed; no replacement edges will be created."),
        tags$p("Changes remain unsaved until Save."),
        cancel_id = session$ns("cancel_capsule_collapse"),
        confirm_id = session$ns("confirm_capsule_collapse"),
        confirm_label = "Collapse capsule"
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$confirm_capsule_collapse, {
      path <- pending_collapse()
      pending_collapse(NULL)
      removeModal()
      if (is.null(path)) return()
      collapse <- .tracer_run_collapse(working_network(), path)
      if (isTRUE(collapse$result$success)) {
        working_network(collapse$result$network)
        select_path(collapse$parent)
      }
      operation_feedback(list(
        result = collapse$result, path_label = path, parent_path = collapse$parent, saved = FALSE
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_capsule_collapse, {
      pending_collapse(NULL)
      removeModal()
    }, ignoreInit = TRUE)

    observeEvent(sidebar$delete_capsule(), {
      if (root_guard("deleted")) return()
      tryCatch({
        plan <- tracer_network_delete_plan(working_network(), selected_path())
        pending_deletion(list(network = working_network(), plan = plan))
        showModal(.tracer_confirm_modal(
          "Delete capsule subtree?",
          tags$p("The following elements and descendants will be deleted:"),
          tags$ul(lapply(plan$deleted_ids, tags$li)),
          tags$p(paste(nrow(plan$removed_edges), "affected edges will also be removed:")),
          if (nrow(plan$removed_edges) > 0L) {
            .tracer_report_table(plan$removed_edges, c(id = "Edge ID", from = "From", to = "To"))
          },
          cancel_id = session$ns("cancel_capsule_deletion"),
          confirm_id = session$ns("confirm_capsule_deletion"),
          confirm_label = "Delete subtree"
        ))
      }, error = function(error) {
        .tracer_show_messages("Could not prepare capsule deletion", conditionMessage(error), "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(input$confirm_capsule_deletion, {
      pending <- pending_deletion()
      pending_deletion(NULL)
      removeModal()
      if (is.null(pending)) return()
      deletion <- .tracer_apply_capsule_deletion(working_network(), pending)
      if (!deletion$ok) {
        .tracer_show_messages("Network changed", deletion$message, "warning")
        return()
      }
      working_network(deletion$network)
      select_path(deletion$parent)
    }, ignoreInit = TRUE)

    observeEvent(input$cancel_capsule_deletion, {
      pending_deletion(NULL)
      removeModal()
    }, ignoreInit = TRUE)

    invisible(NULL)
  })
}
