# =============================================================================
# 03_network.R — Psychometric network (GGM, 7 nodes): estimation, centrality,
#                bridges, bootstrap, sensitivity analyses and NCT between waves
# Follows the procedure of Zhu et al. (2025), Nurse Educ Today 154:106855
# Input  : data/processed/node_scores.csv           (main, n = 233)
#          data/processed/node_scores_25items.csv   (sensitivity A)
#          data/processed/node_scores_straightlining_only.csv (sensitivity B)
#          data/processed/node_scores_no_filter.csv          (sensitivity C)
# Output : results/tables/T5–T11c
#          results/network_bootstrap.rds  (objects used by 04_figures.R)
#          results/nct_waves.rds          (NCT wave 1 vs. wave 2)
# Note   : the bootstrap (2 x 1000 resamples) and the NCT (1000 permutations) take
#          a few minutes. Existing .rds files are reused; delete them to recompute.
# =============================================================================

source("R/00_packages.R")
set.seed(2026)
N_BOOT  <- 1000
N_CORES <- 1   # 1 core = results reproducible with the seed

labels <- c(MAIRS_Cognition = "COG", MAIRS_Ability = "ABI", MAIRS_Vision = "VIS",
            MAIRS_Ethics = "ETH", EBP_Attitude = "ATT", EBP_Skills = "SKI",
            EBP_Knowledge = "KNO")
long_names <- c(COG = "Cognition (AI)", ABI = "Ability (AI)", VIS = "Vision (AI)",
                ETH = "Ethics (AI)", ATT = "EBP attitude", SKI = "EBP skills",
                KNO = "EBP knowledge")
communities <- c(rep("AI readiness (MAIRS-MS)", 4), rep("EBP competence (EBP-COQ)", 3))

read_nodes <- function(f) {
  x <- read_csv(f, show_col_types = FALSE) %>% select(all_of(names(labels)))
  names(x) <- labels
  x
}

estimate <- function(x, threshold = FALSE)
  estimateNetwork(x, default = "EBICglasso", corMethod = "spearman",
                  tuning = 0.5, threshold = threshold, verbose = FALSE)

bridge_idx <- function(net) {
  b <- bridge(net$graph, communities = communities)
  tibble(node = names(b$`Bridge Expected Influence (1-step)`),
         BEI = as.numeric(b$`Bridge Expected Influence (1-step)`),
         bridge_strength = as.numeric(b$`Bridge Strength`))
}

centrality <- function(net) {
  centralityTable(net, standardized = FALSE) %>%
    filter(measure %in% c("ExpectedInfluence", "Strength")) %>%
    select(node, measure, value) %>%
    pivot_wider(names_from = measure, values_from = value) %>%
    rename(EI = ExpectedInfluence, strength = Strength) %>%
    mutate(node = as.character(node), EI_z = as.numeric(scale(EI)))
}

# ---------------------------------------------------------------------------
# 1. Main network
# ---------------------------------------------------------------------------
x <- read_nodes("data/processed/node_scores.csv")
cat("n =", nrow(x), "\n")

# T5. Node descriptives and Spearman correlations (scores are not normal: see T5b)
rho <- cor(x, method = "spearman")
t5 <- bind_cols(tibble(node = names(x), dimension = long_names[names(x)],
                       mean = round(colMeans(x), 2), sd = round(apply(x, 2, sd), 2)),
                as_tibble(round(rho, 2)))
write_csv(t5, "results/tables/T5_node_descriptives_correlations.csv")

net <- estimate(x)
W <- net$graph
dimnames(W) <- list(names(x), names(x))

# T6. Edge weights (regularized partial correlations)
edges <- as.data.frame(as.table(W)) %>%
  filter(as.integer(Var1) < as.integer(Var2)) %>%
  transmute(node1 = as.character(Var1), node2 = as.character(Var2), weight = round(Freq, 3),
            type = ifelse((node1 %in% names(x)[1:4]) == (node2 %in% names(x)[1:4]),
                          "within-domain", "bridge")) %>%
  as_tibble()
write_csv(edges, "results/tables/T6_edge_weights.csv")
write_csv(as_tibble(round(W, 3), rownames = "node"), "results/tables/T6b_weight_matrix.csv")

# T7. Centrality (EI, strength) and bridge centrality (BEI)
cent <- centrality(net) %>% left_join(bridge_idx(net), by = "node") %>%
  mutate(dimension = long_names[node], .after = node) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
write_csv(cent, "results/tables/T7_centrality_bridge.csv")

# ---------------------------------------------------------------------------
# 2. Accuracy and stability (bootstrap)
# ---------------------------------------------------------------------------
cache <- "results/network_bootstrap.rds"
if (file.exists(cache)) {
  tmp <- readRDS(cache); boot_np <- tmp$boot_np; boot_cd <- tmp$boot_cd
} else {
  stats <- c("edge", "expectedInfluence", "bridgeExpectedInfluence")
  boot_np <- bootnet(net, nBoots = N_BOOT, type = "nonparametric", nCores = N_CORES,
                     statistics = stats, communities = communities, verbose = FALSE)
  boot_cd <- bootnet(net, nBoots = N_BOOT, type = "case", nCores = N_CORES,
                     statistics = stats, communities = communities, verbose = FALSE)
}

# T8. 95% bootstrap intervals of the edges
ci <- summary(boot_np, statistics = "edge") %>% as_tibble() %>%
  transmute(edge = id, weight = round(sample, 3), boot_mean = round(mean, 3),
            ci_lower = round(CIlower, 3), ci_upper = round(CIupper, 3),
            q2.5 = round(q2.5, 3), q97.5 = round(q97.5, 3),
            includes_zero = q2.5 <= 0 & q97.5 >= 0)
write_csv(ci, "results/tables/T8_edge_bootstrap_ci.csv")

# T9. Correlation stability coefficients (CS)
cs <- corStability(boot_cd, cor = 0.7, verbose = FALSE)
t9 <- tibble(statistic = names(cs), CS = round(as.numeric(cs), 3),
             interpretation = case_when(CS >= .5 ~ "Ideal (>= 0.50)",
                                        CS >= .25 ~ "Acceptable (>= 0.25)",
                                        TRUE ~ "Insufficient (< 0.25)"))
write_csv(t9, "results/tables/T9_stability_coefficients.csv")

# ---------------------------------------------------------------------------
# 3. Sensitivity analyses
#    A: EBP-COQ with 25 items (reversed items recoded)
#    B: n = 247 (only strict straightlining excluded, 47/47 identical)
#    C: n = 274 (no response-variability filter)
#    D: thresholded EBICglasso (threshold = TRUE), more specific
# ---------------------------------------------------------------------------
nets <- list(
  main_refined            = net,
  A_EBP25items            = estimate(read_nodes("data/processed/node_scores_25items.csv")),
  B_straightlining_only   = estimate(read_nodes("data/processed/node_scores_straightlining_only.csv")),
  C_no_filter             = estimate(read_nodes("data/processed/node_scores_no_filter.csv")),
  D_threshold             = estimate(x, threshold = TRUE)
)
t10 <- bind_rows(lapply(names(nets), function(k) {
  W2 <- nets[[k]]$graph; dimnames(W2) <- list(names(x), names(x))
  as.data.frame(as.table(W2)) %>% filter(as.integer(Var1) < as.integer(Var2)) %>%
    transmute(analysis = k, edge = paste(Var1, "--", Var2), weight = round(Freq, 3))
})) %>% pivot_wider(names_from = analysis, values_from = weight)
write_csv(t10, "results/tables/T10_sensitivity_edges.csv")

t10b <- bind_rows(lapply(names(nets), function(k)
  centrality(nets[[k]]) %>% left_join(bridge_idx(nets[[k]]), by = "node") %>%
    transmute(analysis = k, node, EI = round(EI, 3), BEI = round(BEI, 3))))
write_csv(t10b, "results/tables/T10b_sensitivity_centrality.csv")

cor_sens <- sapply(nets[-1], \(r) cor(r$graph[upper.tri(r$graph)], W[upper.tri(W)]))
write_csv(tibble(analysis = names(cor_sens), r_with_main = round(cor_sens, 3)),
          "results/tables/T10c_sensitivity_correlation.csv")

# ---------------------------------------------------------------------------
# 4. Network comparison between data-collection waves (Network Comparison Test)
#    Wave 1: 25 Jun–08 Jul 2026 (end of 2026-A); wave 2: 10 Nov–02 Dec 2026 (2026-B).
#    Tests: invariance of global structure (M), global strength (S), each edge and
#    EI/BEI of each node (Holm-adjusted p). 1000 permutations.
# ---------------------------------------------------------------------------
cache_nct <- "results/nct_waves.rds"
wave <- read_csv("data/processed/node_scores.csv", show_col_types = FALSE)$wave
x1 <- x[wave == 1, ]; x2 <- x[wave == 2, ]
net_w1 <- estimate(x1); net_w2 <- estimate(x2)
if (file.exists(cache_nct)) {
  nct <- readRDS(cache_nct)
} else {
  set.seed(2026)
  nct <- NCT(net_w1, net_w2, it = N_BOOT, test.edges = TRUE, edges = "all",
             test.centrality = TRUE,
             centrality = c("expectedInfluence", "bridgeExpectedInfluence"),
             communities = rep(1:2, c(4, 3)), p.adjust.methods = "holm",
             progressbar = FALSE, verbose = FALSE)
  saveRDS(nct, cache_nct)
}
t11 <- tibble(test = c("Network structure invariance (M, maximum edge difference)",
                       "Global strength invariance (S)"),
              statistic = round(c(nct$nwinv.real, nct$glstrinv.real), 3),
              p = round(c(nct$nwinv.pval, nct$glstrinv.pval), 3),
              detail = c(sprintf("n wave 1 = %d; n wave 2 = %d", nrow(x1), nrow(x2)),
                         sprintf("Global strength: wave 1 = %.2f; wave 2 = %.2f",
                                 nct$glstrinv.sep[1], nct$glstrinv.sep[2])))
write_csv(t11, "results/tables/T11_nct_waves_global.csv")

W1 <- net_w1$graph; W2 <- net_w2$graph
dimnames(W1) <- dimnames(W2) <- list(names(x), names(x))
pairs <- which(upper.tri(W1), arr.ind = TRUE)
ew <- tibble(n1 = names(x)[pairs[, 1]], n2 = names(x)[pairs[, 2]],
             weight_wave1 = round(W1[pairs], 3), weight_wave2 = round(W2[pairs], 3)) %>%
  mutate(difference = round(weight_wave1 - weight_wave2, 3))
pe <- as_tibble(nct$einv.pvals) %>%
  transmute(n1 = as.character(Var1), n2 = as.character(Var2), p_holm = round(`p-value`, 3))
t11b <- bind_rows(inner_join(ew, pe, by = c("n1", "n2")),
                  inner_join(ew, rename(pe, n1 = n2, n2 = n1), by = c("n1", "n2"))) %>%
  transmute(edge = paste(n1, "--", n2), weight_wave1, weight_wave2, difference, p_holm)
write_csv(t11b, "results/tables/T11b_nct_waves_edges.csv")

t11c <- as.data.frame(nct$diffcen.pval) %>% tibble::rownames_to_column("node") %>%
  as_tibble() %>% mutate(across(-node, ~ round(.x, 3)))
names(t11c)[-1] <- paste0("p_holm_", names(t11c)[-1])
write_csv(t11c, "results/tables/T11c_nct_waves_centrality.csv")

saveRDS(list(net = net, net_w1 = net_w1, net_w2 = net_w2, boot_np = boot_np,
             boot_cd = boot_cd, nets = nets, labels = labels, long_names = long_names,
             communities = communities), cache)

# ---------------------------------------------------------------------------
# Console summary
# ---------------------------------------------------------------------------
cat("\nNon-zero edges:", sum(edges$weight != 0), "of", nrow(edges), "\n")
print(edges %>% arrange(desc(abs(weight))), n = Inf)
cat("\nCentrality and bridge centrality:\n"); print(cent, width = Inf)
cat("\nCS:\n"); print(t9)
cat("\nBootstrap CIs of non-zero edges:\n"); print(ci %>% filter(abs(weight) > 0), n = Inf)
cat("\nCorrelation of edge weights with the main network:\n"); print(round(cor_sens, 3))
cat("\nNCT wave 1 vs wave 2:\n"); print(t11, width = Inf); print(t11b, n = Inf); print(t11c)
