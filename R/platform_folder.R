MODEL_NAMES <- c("GTAP-RD" = "GTAP-RD (default)", GDyn = "GDyn, with foreign ownership of capital",
                 "GETAB-D" = "GETAB-D, with investment by country, migrant workers and state-held assets")
MODEL_ABOUT <- c(
  "GTAP-RD" = "GTAP's recursive dynamic model. Each country's savings and investment are linked through world markets, and all income from capital stays at home.",
  GDyn = "GTAP's dynamic model with foreign ownership. Part of the income from capital goes to foreign owners, and investors adjust step by step to differences in returns.",
  "GETAB-D" = paste("BRASS Digital Lab's own model. It has GTAP-RD's production and trade, and adds who owns capital in which country,",
                    "migrant workers in %s who follow wages, and the foreign assets of %s's governments. It is new and has not",
                    "been reviewed by others, so use it next to GTAP-RD."))

model_about <- function(model, country = "UAE") gsub("%s", in_text(country), MODEL_ABOUT[[model]], fixed = TRUE)

# `grouping` is the id of a user's own regions and sectors, or "" for the standard ones
model_file <- function(folder, model, file, grouping = "") {
  if (!isTRUE(model %in% MODELS)) stop("Unknown model: ", model)
  place <- if (nzchar(grouping)) grouping_path(folder, grouping) else file.path(folder, "model")
  file.path(if (model == MODELS[1]) place else file.path(place, tolower(model)), file)
}

# The model whose dataset describes the regions and sectors: GTAP-RD, or GETAB-D in a
# folder that has no GTAP data, such as the example platform
first_model <- function(folder) {
  has <- function(model) file.exists(model_file(folder, model, "dataset.rds"))
  if (!has(MODELS[1]) && has("GETAB-D")) "GETAB-D" else MODELS[1]
}

# The models that this platform folder has data for
models_in <- function(folder, grouping = "") {
  ready <- function(model) all(file.exists(model_file(folder, model, c("dataset.rds", "baseline.rds"), grouping)))
  Filter(function(model) model == first_model(folder) || ready(model), MODELS)
}
