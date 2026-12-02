# =============================================================================
# 02_psychometrics.R — Descriptives, reliability, CFA and node scores
# Input  : data/processed/analytic_sample.csv     (n = 233)
#          data/processed/sensitivity_sample.csv  (n = 274, no variability filter)
# Output : results/tables/T1_sample_characteristics.csv
#          results/tables/T2_item_descriptives.csv
#          results/tables/T3_reliability.csv
#          results/tables/T4_cfa_fit.csv, T4b_cfa_loadings.csv
#          results/tables/T5b_node_normality.csv
#          data/processed/node_scores*.csv
# =============================================================================

source("R/00_packages.R")
d <- read_csv("data/processed/analytic_sample.csv", show_col_types = FALSE)

mairs <- sprintf("M%02d", 1:22)
ebp   <- sprintf("E%02d", 1:25)

# Negatively worded EBP-COQ items (form numbering) = A11, A14, C2, C4, C6, C11, C13
reversed <- sprintf("E%02d", c(9, 11, 15, 16, 18, 22, 24))
d <- d %>% mutate(across(all_of(reversed), ~ 6L - .x))

dims <- list(
  MAIRS_Cognition = sprintf("M%02d", 1:8),
  MAIRS_Ability   = sprintf("M%02d", 9:16),
  MAIRS_Vision    = sprintf("M%02d", 17:19),
  MAIRS_Ethics    = sprintf("M%02d", 20:22),
  EBP_Attitude    = sprintf("E%02d", 1:13),
  EBP_Skills      = sprintf("E%02d", 14:19),
  EBP_Knowledge   = sprintf("E%02d", 20:25)
)
dim_of <- setNames(rep(names(dims), lengths(dims)), unlist(dims))

# --- T1. Sample characteristics ----------------------------------------------
# In the public data (Zenodo/GitHub) age is not included (see 05_public_data.R).
cat_vars <- c("wave", "sex", "cycle", "methods_course", "uses_ai", "ai_frequency")
tools <- c("tool_chatbots", "tool_reference_managers", "tool_data_analysis",
           "tool_translation_writing", "tool_other")
t1 <- bind_rows(
  lapply(cat_vars, function(v) d %>% count(category = as.character(.data[[v]])) %>%
           mutate(variable = v, pct = round(100 * n / sum(n), 1))),
  lapply(tools, function(v) d %>% summarise(n = sum(.data[[v]], na.rm = TRUE)) %>%
           mutate(variable = "ai_tool", category = sub("tool_", "", v),
                  pct = round(100 * n / nrow(d), 1)))
) %>% select(variable, category, n, pct)
if ("age" %in% names(d)) {
  t1 <- bind_rows(tibble(variable = "age", category = sprintf("Mean %.1f (SD %.1f); range %d–%d",
                    mean(d$age, na.rm = TRUE), sd(d$age, na.rm = TRUE),
                    min(d$age, na.rm = TRUE), max(d$age, na.rm = TRUE)),
                    n = sum(!is.na(d$age)), pct = NA), t1)
}
write_csv(t1, "results/tables/T1_sample_characteristics.csv")

# --- T2. Item descriptives ------------------------------------------------------
it <- c(mairs, ebp)
t2 <- describe(d[it]) %>% as.data.frame() %>%
  transmute(item = it, dimension = dim_of[it], reversed = it %in% reversed,
            mean = round(mean, 2), sd = round(sd, 2),
            skewness = round(skew, 2), kurtosis = round(kurtosis, 2),
            pct_floor = sapply(it, \(i) round(100 * mean(d[[i]] == 1), 1)),
            pct_ceiling = sapply(it, \(i) round(100 * mean(d[[i]] == 5), 1)))

# Corrected item-total correlation and alpha if item deleted (within dimension)
r_it <- bind_rows(lapply(names(dims), function(k) {
  a <- psych::alpha(d[dims[[k]]], check.keys = FALSE, warnings = FALSE)
  tibble(item = dims[[k]], r_item_total = round(a$item.stats$r.drop, 2),
         alpha_if_deleted = round(a$alpha.drop$raw_alpha, 2))
}))
t2 <- left_join(t2, r_it, by = "item")
write_csv(t2, "results/tables/T2_item_descriptives.csv")

# --- T3. Reliability: alpha and omega (one-factor CFA per dimension) -------------
omega_cfa <- function(items) {
  m <- paste("F =~", paste(items, collapse = " + "))
  f <- cfa(m, data = d, std.lv = TRUE)
  s <- standardizedSolution(f)
  l <- s$est.std[s$op == "=~"]
  sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
}
reliability <- function(ds, suffix = "") bind_rows(lapply(names(ds), function(k) {
  x <- d[ds[[k]]]
  tibble(dimension = paste0(k, suffix), n_items = length(ds[[k]]),
         alpha = round(psych::alpha(x, warnings = FALSE)$total$raw_alpha, 3),
         omega = round(omega_cfa(ds[[k]]), 3),
         mean_inter_item_r = round(mean(cor(x)[lower.tri(cor(x))]), 3))
}))
t3 <- bind_rows(reliability(dims),
  tibble(dimension = c("MAIRS_total", "EBP_total"), n_items = c(22, 25),
         alpha = round(c(psych::alpha(d[mairs], warnings = FALSE)$total$raw_alpha,
                         psych::alpha(d[ebp],   warnings = FALSE)$total$raw_alpha), 3)))

# --- T4. CFA (WLSMV, ordinal items) ---------------------------------------------
model <- function(ds) paste(sapply(names(ds), \(k)
  paste(k, "=~", paste(ds[[k]], collapse = " + "))), collapse = "\n")
fits <- list(
  MAIRS_MS = cfa(model(dims[1:4]), data = d, ordered = mairs, estimator = "WLSMV", std.lv = TRUE),
  EBP_COQ  = cfa(model(dims[5:7]), data = d, ordered = ebp,   estimator = "WLSMV", std.lv = TRUE)
)

# Method effect of negative wording (EBP-COQ): the 7 reversed items do not correlate
# with the positive items but do correlate with each other. The 3-factor model is
# compared with a model that adds an orthogonal method factor (negatively worded items).
m_method <- paste(model(dims[5:7]),
                  paste("NEG =~", paste(reversed, collapse = " + ")),
                  paste("NEG ~~ 0*", names(dims)[5:7], collapse = "\n"), sep = "\n")
fits$EBP_COQ_method_factor <- cfa(m_method, data = d, ordered = ebp,
                                  estimator = "WLSMV", std.lv = TRUE)

# Refined version: positively worded items only (MAIN version for the network)
dims_ref <- dims
dims_ref[5:7] <- lapply(dims[5:7], \(v) setdiff(v, reversed))
ebp_ref <- unlist(dims_ref[5:7])
fits$EBP_COQ_refined <- cfa(model(dims_ref[5:7]), data = d, ordered = ebp_ref,
                            estimator = "WLSMV", std.lv = TRUE)

idx <- c("chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "tli.scaled",
         "rmsea.scaled", "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled", "srmr")
t4 <- bind_rows(lapply(names(fits), function(k) {
  f <- fits[[k]]
  v <- if (lavInspect(f, "converged")) fitMeasures(f, idx) else rep(NA, length(idx))
  as_tibble(as.list(round(v, 3))) %>% mutate(model = k, converged = lavInspect(f, "converged"),
                                             .before = 1)
}))
write_csv(t4, "results/tables/T4_cfa_fit.csv")
t4b <- bind_rows(lapply(names(fits), function(k)
  standardizedSolution(fits[[k]]) %>% filter(op == "=~") %>%
    transmute(model = k, factor = lhs, item = rhs, loading = round(est.std, 3),
              p = round(pvalue, 4))))
write_csv(t4b, "results/tables/T4b_cfa_loadings.csv")

t3 <- bind_rows(t3, reliability(dims_ref[5:7], suffix = "_refined"))
write_csv(t3, "results/tables/T3_reliability.csv")

# --- Dimension scores (item means) -> network nodes -----------------------------
# Main: refined EBP-COQ. Sensitivity: 25 items with reversed items recoded.
score <- function(b, ds) bind_cols(b[c("id", "wave")], as_tibble(lapply(ds, \(v) rowMeans(b[v]))))
scores <- score(d, dims_ref)
write_csv(scores, "data/processed/node_scores.csv")
write_csv(score(d, dims), "data/processed/node_scores_25items.csv")

# Sensitivity samples (refined EBP-COQ):
#   straightlining_only (n = 247): only strict straightlining excluded (47/47 identical responses)
#   no_filter (n = 274): no variability filter at all
s <- read_csv("data/processed/sensitivity_sample.csv", show_col_types = FALSE)
write_csv(score(filter(s, !straightliner), dims_ref), "data/processed/node_scores_straightlining_only.csv")
write_csv(score(s, dims_ref),                         "data/processed/node_scores_no_filter.csv")

# --- T5b. Normality of the node scores (justifies Spearman correlations) ---------
t5b <- bind_rows(lapply(names(dims_ref), function(k) {
  x <- scores[[k]]; sw <- shapiro.test(x)
  tibble(node = k, shapiro_W = round(sw$statistic, 3), p = signif(sw$p.value, 2),
         skewness = round(psych::skew(x), 2), kurtosis = round(psych::kurtosi(x), 2))
}))
write_csv(t5b, "results/tables/T5b_node_normality.csv")

# --- Console summary --------------------------------------------------------------
print(t3)
print(t4 %>% select(model, converged, cfi.scaled, tli.scaled, rmsea.scaled, srmr))
cat("\nItems with corrected item-total r < 0.30:\n")
print(t2 %>% filter(r_item_total < .30) %>% select(item, dimension, reversed, r_item_total, alpha_if_deleted))
cat("\nCFA loadings < 0.40:\n"); print(t4b %>% filter(loading < .40))
cat("\nNormality of node scores (Shapiro-Wilk):\n"); print(t5b)
