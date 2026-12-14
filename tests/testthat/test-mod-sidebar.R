test_that("the sidebar exposes network-wide controls and capsule actions", {
  ui <- htmltools::renderTags(mod_sidebar_ui("sidebar"))$html

  expect_match(ui, "Network Tree ZIP", fixed = TRUE)
  expect_match(ui, "Save", fixed = TRUE)
  expect_match(ui, "Reset", fixed = TRUE)
  expect_match(ui, "Import ZIP as new capsule", fixed = TRUE)
  expect_match(ui, "Session", fixed = TRUE)
})
