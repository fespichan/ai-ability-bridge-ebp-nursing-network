# =============================================================================
# run_all.R — Reproduces the complete analysis in order
# Open the .Rproj file in RStudio and run: source("run_all.R")
# =============================================================================
raw_file <- file.path("..", "resultados_formulario_final",
  "Formulario 1 — Consentimiento e identificación_ IA_y competencias_investg_Submissions_Submissions_2026-12-02.csv")
if (file.exists(raw_file)) {
  source("R/01_cleaning.R")        # only with access to the raw data (not public)
} else {
  message("Raw data not available: starting from data/processed/ (de-identified data).")
}
source("R/02_psychometrics.R")     # descriptives, reliability, CFA, node scores, normality
source("R/03_network.R")           # GGM network, EI, BEI, bootstrap, sensitivity, NCT
source("R/04_figures.R")           # figures in English (no suffix) and Spanish (_es)
