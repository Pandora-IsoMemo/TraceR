app_rows <- function(ids, types, from = "", to = "") {
  data <- new_tracer_table()$data[rep(1L, length(ids)), , drop = FALSE]
  data[] <- ""
  data$ID <- ids
  data$Type <- types
  data$From <- from
  data$To <- to
  data
}

app_network <- function() {
  new_tracer_network(app_rows(
    c("Root.N1", "Root.N2", "Root.E1", "Root.C1", "Root.C1.N1"),
    c("node", "node", "edge", "capsule", "node"),
    from = c("", "", "Root.N1", "", ""), to = c("", "", "Root.N2", "", "")
  ))
}

external_connections_network <- function() {
  elements <- app_rows(
    c(
      "Root.N0", "Root.C1", "Root.C1.N1", "Root.C1.C2",
      "Root.C1.C2.N1", "Root.C1.C2.N2", "Root.C2", "Root.C2.N1",
      "Root.C3", "Root.C3.N1", "Root.C4", "Root.C4.N1",
      "Root.C10", "Root.C10.N1"
    ),
    c(
      "node", "capsule", "node", "capsule", "node", "node",
      "capsule", "node", "capsule", "node", "capsule", "node",
      "capsule", "node"
    )
  )
  edges <- app_rows(
    c(
      "Root.E1", "Root.E2", "Root.E3", "Root.E4", "Root.E5",
      "Root.E6", "Root.C1.E7", "Root.E8", "Root.E9", "Root.E10"
    ),
    rep("edge", 10L),
    from = c(
      "Root.N0", "Root.C1.N1", "Root.C1.N1", "Root.N0", "Root.N0",
      "Root.C1.N1", "Root.C1.N1", "Root.C1.C2.N1", "Root.C4.N1",
      "Root.C10.N1"
    ),
    to = c(
      "Root.C1.N1", "Root.C2.N1", "Root.C2", "Root.C1.C2.N1",
      "Root.C1.C2.N2", "Root.C3", "Root.C1.C2.N1", "Root.N0",
      "Root.C3.N1", "Root.C1.N1"
    )
  )
  new_tracer_network(rbind(elements, edges))
}
