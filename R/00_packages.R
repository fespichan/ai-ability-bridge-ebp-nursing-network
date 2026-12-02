# =============================================================================
# 00_packages.R — Installs (if missing) and loads the packages used in the analysis
# Called from the other scripts with source("R/00_packages.R").
# R version used: 4.5.2
# =============================================================================

packages <- c("readr", "dplyr", "tidyr",                     # data handling
              "psych", "lavaan", "GPArotation",              # psychometrics
              "qgraph", "bootnet", "networktools",           # network analysis
              "NetworkComparisonTest",
              "ggplot2")                                     # figures

missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")

suppressPackageStartupMessages(invisible(lapply(packages, library, character.only = TRUE)))

# The project must be run from its root folder (open the .Rproj file in RStudio)
if (!dir.exists("R") || !dir.exists("data")) {
  stop("Run the scripts with the working directory set to the project root (open the .Rproj file).")
}
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
