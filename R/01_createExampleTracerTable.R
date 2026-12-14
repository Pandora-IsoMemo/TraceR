#' Create a deterministic example TraceR table
#'
#' Creates a small research workflow with five ordinary nodes, one capsule,
#' and five directed edges. This function returns only the root table.
#' Use [createExampleTracerNetwork()] for the example including the capsule's
#' nested analysis workflow.
#'
#' @return A valid `tracer_table`.
#' @export
#' @examples
#' table <- createExampleTracerTable()
#' validate_tracer_table(table)
createExampleTracerTable <- function() {
  data <- data.frame(
    ID = c(
      "Root.N1", "Root.N2", "Root.N3", "Root.C1", "Root.N4", "Root.N5",
      "Root.E1", "Root.E2", "Root.E3", "Root.E4", "Root.E5"
    ),
    Label = c(
      "Research question", "Collect data", "Clean data", "Analyze data",
      "Review results", "Publish results", "defines", "prepares",
      "input for", "produces", "approved for"
    ),
    Type = c(rep("node", 3), "capsule", rep("node", 2), rep("edge", 5)),
    From = c(rep("", 6), "Root.N1", "Root.N2", "Root.N3", "Root.C1", "Root.N4"),
    To = c(rep("", 6), "Root.N2", "Root.N3", "Root.C1", "Root.N4", "Root.N5"),
    `Unique identifier` = rep("", 11),
    `Optional 1` = c(rep("Research team", 6), rep("", 5)),
    `Optional 2` = c(
      "Completed", "Completed", "In progress", "In progress", "Planned",
      "Planned", rep("", 5)
    ),
    `Optional 3` = c(
      "Define the study objective", "Gather the required observations",
      "Prepare data for analysis", "Analyze the collected data",
      "Check and approve the findings", "Share the final results",
      rep("", 5)
    ),
    `Optional 4` = rep("", 11),
    `Optional 5` = rep("", 11),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  new_tracer_table(data)
}

#' Create a deterministic example TraceR network
#'
#' Extends [createExampleTracerTable()] with a small workflow inside the
#' Analyze data capsule (`C1`): summarize data, fit a model, and evaluate it.
#' It also contains a nested capsule (`C1.C2`) and edges crossing hierarchy
#' levels in both directions, including parallel edges that aggregate in the
#' root graph. IDs and edge references use absolute hierarchical identifiers.
#'
#' @return A valid `tracer_network`.
#' @export
#' @examples
#' network <- createExampleTracerNetwork()
#' get_tracer_table(network, "Root.C1")
createExampleTracerNetwork <- function() {
  ids <- c(
    "Root.C1.N1", "Root.C1.N2", "Root.C1.N3", "Root.C1.C2", "Root.C1.C2.N1",
    "Root.C1.E1", "Root.C1.E2", "Root.C1.E3",
    "Root.E6", "Root.E7", "Root.E8", "Root.E9", "Root.E10"
  )
  from <- c(
    rep("", 5), "Root.C1.N1", "Root.C1.N2", "Root.C1.N2",
    "Root.N3", "Root.N3", "Root.C1.N3", "Root.C1.N3", "Root.C1.C2.N1"
  )
  to <- c(
    rep("", 5), "Root.C1.N2", "Root.C1.N3", "Root.C1.C2.N1",
    "Root.C1.N1", "Root.C1.N2", "Root.N4", "Root.N3", "Root.N5"
  )
  n <- length(ids)
  data <- data.frame(
    ID = ids,
    Label = c(
      "Summarize data", "Fit model", "Evaluate model", "Robustness checks",
      "Sensitivity analysis", "informs", "assessed by", "stress-tested by",
      "cleaned data to summary", "cleaned data to model", "results to review",
      "feedback to cleaning", "sensitivity to publication"
    ),
    Type = c("node", "node", "node", "capsule", "node", rep("edge", 8)),
    From = from,
    To = to,
    `Unique identifier` = rep("", n),
    `Optional 1` = c(rep("Research team", 3), "Research team", "Research team", rep("", 8)),
    `Optional 2` = c("Completed", "In progress", "Planned", "Planned", "Planned", rep("", 8)),
    `Optional 3` = c(
      "Explore distributions and summarize observations",
      "Estimate model parameters from the prepared data",
      "Check model fit and interpret the results",
      "Nested capsule inside Analyze data",
      "Test how results change under other assumptions",
      rep("", 8)
    ),
    `Optional 4` = rep("", n),
    `Optional 5` = c(
      rep("", 5), "", "", "within a capsule, into a nested capsule",
      "cross-level: root node into a capsule (aggregates with E3)",
      "cross-level: same projected edge as E6, aggregated in the root graph",
      "cross-level: out of a capsule to a root node",
      "cross-level: reverse direction stays separate in the root graph",
      "cross-level: from two levels deep to a root node"
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  new_tracer_network(rbind(createExampleTracerTable()$data, data))
}
