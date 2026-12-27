test_that("the About box links every related publication", {
  html <- as.character(about_box())
  for (doi in UAEopenCepa::related_publications()$doi) expect_match(html, paste0("https://doi.org/", doi), fixed = TRUE)
  expect_match(html, as.character(utils::packageVersion("UAEopenCepApp")), fixed = TRUE)
})
