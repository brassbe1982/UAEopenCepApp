test_that("the investment screen shows a run and explains an old one", {
  runs <- reactiveVal(list(New = example_fdi_run("New"), Old = example_run("Old")))
  testServer(fdi_server, args = list(runs = runs), {
    session$setInputs(run = "New", region = "uae", side = "host", year = "2026", partner = "")
    expect_match(output$partners, "Tariff cuts")
    expect_no_match(output$partners, "Investment measures")
    expect_match(output$by_partner, "FDI in the United Arab Emirates")
    session$setInputs(run = "Old")
    expect_match(output$note$html, "before version 0.7.0")
    expect_error(output$partners, class = "shiny.silent.error")
  })
})
