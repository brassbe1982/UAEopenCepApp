test_that("every page has the links and the switch between light and dark mode", {
  for (page in list(login_ui("login"), top_bar())) {
    html <- as.character(page)
    expect_match(html, "https://github.com", fixed = TRUE)
    expect_match(html, GTAP_PAGE, fixed = TRUE)
    expect_match(html, "mode-switch", fixed = TRUE)
  }
  withr::local_envvar(CEPA_GITHUB = "https://github.com/example/project")
  expect_match(as.character(top_bar()), "https://github.com/example/project", fixed = TRUE)
})

test_that("the design files are in the package", {
  files <- c("platform.css", "platform.js", "brass-digital-lab.png")
  expect_true(all(file.exists(system.file("www", files, package = "UAEopenCepApp"))))
  expect_length(system.file("www", files, package = "UAEopenCepApp"), 3)
})
