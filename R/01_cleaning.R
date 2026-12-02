# =============================================================================
# 01_cleaning.R — Data cleaning and de-identification
# Project: AI readiness and research competence in nursing students,
#          Faculty of Health Sciences, Universidad Nacional del Callao (UNAC), 2026
#          (psychometric network approach, 7 nodes)
# Input  : ../resultados_formulario_final/Formulario 1 — Consentimiento e
#          identificación_ IA_y competencias_investg_Submissions_Submissions_2026-12-02.csv
#          (final Tally export; NOT included in the repository)
# Output : data/processed/analytic_sample.csv     (valid cases, no identifiers)
#          data/processed/sensitivity_sample.csv  (no variability filter; flags
#                                                  straightliner and near_invariant)
#          results/tables/T0_participant_flow.csv
# Note   : the raw file is never modified. Names and national ID numbers (DNI)
#          never leave this script (Peruvian Personal Data Protection Law 29733).
# =============================================================================

source("R/00_packages.R")

# Raw data: Tally export with identifiers (name, DNI). NOT distributed (Law 29733).
# This script is published for transparency only; to replicate the analysis,
# start from data/processed/ (de-identified data).
raw_file <- file.path("..", "resultados_formulario_final",
  "Formulario 1 — Consentimiento e identificación_ IA_y competencias_investg_Submissions_Submissions_2026-12-02.csv")
if (!file.exists(raw_file)) stop("Raw data not available: run 02_psychometrics.R directly.")

raw <- read_csv(raw_file, col_types = cols(.default = col_character()),
                locale = locale(encoding = "UTF-8"))

# --- Rename by position (column order follows the Tally form) ------------------
mairs <- sprintf("M%02d", 1:22)   # MAIRS-MS items
ebp   <- sprintf("E%02d", 1:25)   # EBP-COQ items
names(raw) <- c("submission_id", "respondent_id", "date", "consent",
                "name", "dni", "cycle_s1",
                "age", "sex", "cycle", "methods_course", "uses_ai",
                "ai_frequency", "ai_tools",
                "tool_chatbots", "tool_reference_managers", "tool_data_analysis",
                "tool_translation_writing", "tool_other",
                mairs, ebp)
items <- c(mairs, ebp)

# Date: the final Tally export (02-12-2026) uses the format yyyy-mm-dd hh:mm:ss
# (earlier exports used dd/mm/yyyy hh:mm; both are accepted).
# Wave 1 = end of semester 2026-A (25 Jun to 08 Jul 2026);
# Wave 2 = semester 2026-B (10 Nov to 02 Dec 2026).
# Response options of the form are in Spanish; they are recoded to English.
d <- raw %>%
  mutate(date = as.POSIXct(date, tryFormats = c("%Y-%m-%d %H:%M:%OS", "%d/%m/%Y %H:%M"),
                           tz = "America/Lima"),
         wave = ifelse(as.integer(format(date, "%m")) %in% 6:7, 1L, 2L),
         across(all_of(items), as.integer),
         sex = recode(sex, "Femenino" = "Female", "Masculino" = "Male",
                      "Prefiero no decir" = "Prefer not to say"),
         across(c(methods_course, uses_ai), ~ recode(.x, "Sí" = "Yes", "No" = "No")),
         ai_frequency = recode(ai_frequency, "Diario" = "Daily", "Semanal" = "Weekly",
                               "Mensual" = "Monthly", "Rara vez" = "Rarely",
                               "Nunca" = "Never"),
         across(starts_with("tool_"), ~ as.integer(!is.na(.x) & .x %in% c("true", "TRUE", "1", "Sí")))) %>%
  arrange(date)
stopifnot(!any(is.na(d$date)))

# --- Exclusion criteria (applied sequentially) ---------------------------------
flow <- tibble(step = "Records received on the platform", n = nrow(d))

d1 <- d %>% filter(consent == "Sí")
flow <- add_row(flow, step = "Excluded: no informed consent", n = nrow(d) - nrow(d1))

# Minors: no consent from a legal representative and no assent (CIOMS guideline 17).
# Excluded (team decision, 25-11-2026).
d1b <- d1 %>% filter(is.na(suppressWarnings(as.integer(age))) |
                     suppressWarnings(as.integer(age)) >= 18)
flow <- add_row(flow, step = "Excluded: younger than 18 years", n = nrow(d1) - nrow(d1b))

d2 <- d1b %>% filter(if_all(all_of(items), ~ !is.na(.x)))
flow <- add_row(flow, step = "Excluded: incomplete questionnaire", n = nrow(d1b) - nrow(d2))

# Duplicates by DNI: the first response (chronological order) is kept.
# 37 students submitted the form more than once (32 of them in both waves).
d3 <- d2 %>% mutate(dni = gsub("\\D", "", dni)) %>% distinct(dni, .keep_all = TRUE)
flow <- add_row(flow, step = "Excluded: duplicate participation (same DNI; first response kept)",
                n = nrow(d2) - nrow(d3))

# Careless responding (low variability):
#  - straightlining: the same option in all 47 items (within-person SD = 0);
#  - near-invariant pattern (rule B, team decision 01-12-2026): >= 90% of the
#    responses (>= 43 of 47) in the same option.
# Both patterns are inconsistent with the 7 negatively worded EBP-COQ items.
mode_share <- function(v) max(tabulate(v, nbins = 5)) / length(v)
d3 <- d3 %>%
  mutate(sd_within = apply(across(all_of(items)), 1, sd),
         mode_prop = apply(across(all_of(items)), 1, mode_share),
         straightliner = sd_within == 0,
         near_invariant = !straightliner & mode_prop >= 0.9)
d4 <- d3 %>% filter(!straightliner)
flow <- add_row(flow, step = "Excluded: invariant pattern (same option in all 47 items)",
                n = nrow(d3) - nrow(d4))
d5 <- d4 %>% filter(!near_invariant)
flow <- add_row(flow, step = "Excluded: near-invariant pattern (>= 43 of 47 items in the same option)",
                n = nrow(d4) - nrow(d5))
flow <- add_row(flow, step = "Final analytic sample", n = nrow(d5))

# --- De-identification: identifiers removed, sequential ID assigned -------------
deidentify <- function(x) {
  x %>%
    mutate(id = sprintf("P%03d", row_number()), age = as.integer(age)) %>%
    select(id, wave, age, sex, cycle, methods_course, uses_ai, ai_frequency,
           starts_with("tool_"), all_of(items), any_of(c("straightliner", "near_invariant")))
}

write_csv(deidentify(d5) %>% select(-straightliner, -near_invariant),
          "data/processed/analytic_sample.csv")
write_csv(deidentify(d3), "data/processed/sensitivity_sample.csv")
write_csv(flow, "results/tables/T0_participant_flow.csv")

print(flow, n = Inf)
cat("\nAnalytic sample by wave:\n"); print(table(d5$wave))
cat("\nStraightliners by selected option:\n"); print(table(d3$M01[d3$straightliner]))
