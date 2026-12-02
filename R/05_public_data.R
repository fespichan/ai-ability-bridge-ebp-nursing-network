# =============================================================================
# 05_public_data.R — Additional protection of the de-identified data for public release
# Input  : data/processed/analytic_sample.csv, sensitivity_sample.csv (internal)
# Output : public/data/processed/analytic_sample.csv, sensitivity_sample.csv
#
# To reduce the risk of re-identification (Peruvian Law 29733), the observable
# quasi-identifiers (age, sex, cycle) are generalized:
#   - age is removed (with age, even grouped in ranges, 16 combinations of
#     wave x age x sex x cycle were unique);
#   - academic cycle is grouped into two levels: "I–IV" and "V–X";
#   - sex "Prefer not to say" -> NA.
# Result: every wave x sex x cycle combination contains at least 4 people
# (except for non-reported sex, which is not observable from outside).
# The 47 items and the wave are unchanged, so psychometrics and the network are
# reproduced exactly. Age (mean, SD, range) is reported in aggregate form only.
# =============================================================================
source("R/00_packages.R")
dir.create("public/data/processed", recursive = TRUE, showWarnings = FALSE)

protect <- function(x) {
  x %>%
    mutate(cycle = ifelse(cycle %in% c("I–II", "III–IV"), "I–IV", "V–X"),
           sex = ifelse(sex == "Prefer not to say", NA, sex)) %>%
    select(-age)
}
for (f in c("analytic_sample.csv", "sensitivity_sample.csv")) {
  b <- read_csv(file.path("data/processed", f), show_col_types = FALSE)
  p <- protect(b)
  write_csv(p, file.path("public/data/processed", f), na = "")
  k <- p %>% filter(!is.na(sex)) %>% count(wave, sex, cycle) %>% pull(n)
  cat(f, ": n =", nrow(p), "; minimum k (wave x sex x cycle) =", min(k), "\n")
}
