# Fills in the About section of both repositories on GitHub. Run it once in RStudio.
# It uses the GitHub sign-in that R already has (the one that install_github() uses).
if (!requireNamespace("gh", quietly = TRUE)) install.packages("gh")

about <- function(repo, description, topics) {
  gh::gh("PATCH /repos/brassbe1982/{repo}", repo = repo, description = description,
         homepage = "https://brassbe1982.github.io/UAEopenCepa/")
  gh::gh("PUT /repos/brassbe1982/{repo}/topics", repo = repo, names = as.list(topics))
  message("Done: https://github.com/brassbe1982/", repo)
}

shared <- c("r", "cge-model", "computable-general-equilibrium", "trade-policy", "international-trade",
            "free-trade-agreement", "tariffs", "gtap", "uae")

about("UAEopenCepa", paste(
  "What would a trade agreement change, for whom, and how sure can we be? R package for dynamic general",
  "equilibrium (CGE) analysis of trade agreements, year by year: tariffs, foreign investment by country pair,",
  "migrant workers and state-held assets. Runs GETAB-D, GTAP-RD and GDyn without GEMPACK."),
  c(shared, "r-package"))

about("UAEopenCepApp", paste(
  "Shiny platform for ministries and research teams: build trade agreement scenarios, run dynamic general",
  "equilibrium (CGE) models in the background, compare effects on GDP, income, trade, investment and jobs,",
  "and download reports. Powered by UAEopenCepa."),
  c(shared, "shiny", "shiny-apps"))
