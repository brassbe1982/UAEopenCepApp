standard <- read_mapping()

test_that("a user can move rows to a group and split them again", {
  india <- which(standard$regions$gtap == "ind")
  china <- which(standard$regions$gtap == "chn")
  x <- put_in_group(standard$regions, "region", c(india, china), "Asian giants")
  expect_equal(x$region[c(india, china)], rep("asiangiant", 2))
  # Its standard code comes back with its name, so earlier scenarios fit again
  x <- put_in_group(x, "region", india, "India")
  expect_equal(x$region[india], "india")
  x <- put_in_group(x, "region", china, "india")
  expect_equal(x$label[china], "India")
  expect_error(put_in_group(x, "region", china, " "), "type a new name")
})

test_that("a grouping that the models cannot use is refused, with the reason", {
  expect_silent(check_grouping(standard))
  with <- function(part, code, rows, name) { m <- standard; m[[part]] <- put_in_group(m[[part]], code, rows, name); m }
  r <- standard$regions
  expect_error(check_grouping(with("regions", "region", r$gtap %in% c("are", "sau"), "Gulf")), "must stay a region of its own")
  s <- standard$sectors
  expect_error(check_grouping(with("sectors", "sector", s$gtap %in% c("wht", "cns"), "Mixed")), "Mixed has both")
  expect_error(check_grouping(with("regions", "region", r$gtap != "are", "World")), "There are 2 regions")
  all <- standard
  all$sectors$label <- all$sectors$name
  all$sectors$sector <- group_codes(all$sectors$name)
  expect_error(check_grouping(all), "There are 65 sectors")
  few <- all
  few$sectors <- put_in_group(few$sectors, "sector", 30:45, "Goods")
  few$sectors <- put_in_group(few$sectors, "sector", 46:65, "Services")
  expect_error(check_grouping(few), "too many for one run")
})

test_that("an edited file comes back, and a wrong one is refused", {
  path <- withr::local_tempfile(fileext = ".csv")
  x <- standard$sectors
  x$label[x$gtap %in% c("oil", "gas")] <- c("Crude oil", "Natural gas")
  write.csv(x[rev(seq_len(nrow(x))), ], path, row.names = FALSE, fileEncoding = "UTF-8")
  back <- read_group_file(path, "sector", standard$sectors)
  expect_equal(back$gtap, standard$sectors$gtap)
  expect_equal(back$sector[back$gtap == "oil"], "crudeoil")
  expect_equal(back$sector[back$gtap == "wht"], "agri")
  write.csv(x[-1, ], path, row.names = FALSE)
  expect_error(read_group_file(path, "sector", standard$sectors), "each GTAP code once")
})

# Four regions and three products, with trade that is easy to follow

test_that("only its maker or an administrator deletes a grouping, and not while it is in use", {
  folder <- new_folder()
  add_user(folder, "sara", "local-test-only-1", "Sara", "analyst")
  path <- file.path(folder, "groupings", "gulf")
  dir.create(path, recursive = TRUE)
  saveRDS(list(id = "gulf", name = "Gulf", user = "sara", mapping = standard), file.path(path, "about.rds"))
  expect_error(delete_grouping(folder, list(username = "omar", role = "analyst"), "gulf"), "Only the person who made it")
  expect_error(delete_grouping(folder, list(username = "sara", role = "viewer"), "gulf"), "Only the person who made it")
  expect_error(delete_grouping(folder, list(username = "sara", role = "analyst"), "../runs"), "Unknown grouping")
  job <- file.path(folder, "jobs", "1")
  dir.create(job, recursive = TRUE)
  process <- ps::ps_handle()
  saveRDS(list(id = "1", name = "x", user = "sara", created = Sys.time(), grouping = "gulf", pid = Sys.getpid(),
               started = ps::ps_create_time(process)), file.path(job, "job.rds"))
  expect_error(delete_grouping(folder, list(username = "sara", role = "analyst"), "gulf"), "Wait until it has finished")
  file.create(file.path(job, "finished"))
  delete_grouping(folder, list(username = "sara", role = "analyst"), "gulf")
  expect_false(dir.exists(path))
})

test_that("scenarios with a user's own groups are listed apart", {
  own <- "GTAP 10, 2014, own grouping \"Gulf (six)\", 20 regions, 10 sectors"
  runs <- list(A = example_run("A"), B = example_run("B", dataset = own))
  expect_named(run_choices(runs, "Invented data"), c("Current data", "Own regions and sectors: Gulf (six)"))
})

# The tests below need GTAP data. Set CEPA_SOURCE to a folder made by save_source(),
# and CEPA_PLATFORM_MODEL to a platform's model folder.
real_source <- function() {
  folder <- Sys.getenv(c("CEPA_SOURCE", "CEPA_PLATFORM_MODEL"))
  skip_if(!all(nzchar(folder)), "Set CEPA_SOURCE and CEPA_PLATFORM_MODEL to test users' own regions and sectors")
  folder
}

test_that("a small grouping keeps the world's totals, and runs with every model", {
  folder <- real_source()
  platform <- withr::local_tempdir()
  file.symlink(folder[2], file.path(platform, "model"))
  if (!has_source(platform)) skip("The model folder has no source")
  small <- standard
  small$regions <- put_in_group(small$regions, "region", !small$regions$gtap %in% c("are", "ind"), "Rest of the world")
  small$sectors <- put_in_group(small$sectors, "sector", small$sectors$gtap %in% UAEopenCepa:::GTAP_SERVICES, "Services")
  goods <- !small$sectors$gtap %in% c(UAEopenCepa:::GTAP_SERVICES, "oil", "gas")
  small$sectors <- put_in_group(small$sectors, "sector", goods, "Other goods")
  dir.create(file.path(platform, "groupings", "small"), recursive = TRUE)
  saveRDS(list(id = "small", name = "Small", user = "sara", created = Sys.time(), mapping = check_grouping(small),
               dataset = "GTAP 10, 2014, own grouping \"Small\", 3 regions, 3 sectors"),
          file.path(platform, "groupings", "small", "about.rds"))
  expect_equal(nrow(list_groupings(platform)), 1)
  build_grouping(platform, "small")
  expect_equal(list_groupings(platform)$name, c(STANDARD_GROUPING, "Small"))
  expect_equal(models_in(platform, "small"), models_in(platform))

  first <- grouping_dataset(platform)
  data <- grouping_dataset(platform, "small")
  total <- function(d, h) sum(d$files$gtapdata[[h]])
  for (h in c("vdpp", "evfb", "vcif", "pop")) expect_equal(total(data, h), total(first, h), tolerance = 1e-6)
  expect_equal(sum(data$fdi[, "india", "uae"]), sum(first$fdi[, "india", "uae"]))
  # The UAE's economy is the same in both
  gdp <- function(id) readRDS(model_file(platform, "GTAP-RD", "baseline.rds", id))$levels$y2035$gdp[["uae"]]
  expect_equal(gdp("small"), gdp(""), tolerance = 1e-3)

  cuts <- published_cuts("india", mapping_of(data), load_source(folder[1]))
  for (model in models_in(platform)) {
    run <- run_model(readRDS(model_file(platform, model, "dataset.rds", "small")), readRDS(model_file(platform, model, "baseline.rds", "small")),
                     cuts, "Test", progress = function(...) NULL, closure = closure_choice(labour = if (model == "GETAB-D") "full" else "uae"))
    gdp <- run$results[run$results$measure == "gdp" & run$results$region == "uae" & run$results$year == 2035, ]
    expect_gt(gdp$percent, 0.05)
    expect_equal(run$mapping, mapping_of(data))
  }
})
