# =============================================================================
# 04_figures.R — Figures of the psychometric network
# Input  : results/network_bootstrap.rds (created by 03_network.R)
#          results/tables/T7_centrality_bridge.csv
# Output : results/figures/F1–F6 as PNG (300 dpi) and PDF (vector)
#          English figures: no suffix (e.g. F1_network.png)
#          Spanish figures: suffix _es (for the UNAC report)
#
# Figures are drawn at print size (~16 cm wide) so that text keeps its size when
# inserted in a document (recommended width: 16 cm).
# This script only draws: it can be edited and re-run without repeating the bootstrap.
# =============================================================================

source("R/00_packages.R")
LANGUAGES <- c("en", "es")

obj <- readRDS("results/network_bootstrap.rds")
codes <- unname(obj$labels)                       # COG, ABI, VIS, ETH, ATT, SKI, KNO
cent_tab <- read_csv("results/tables/T7_centrality_bridge.csv", show_col_types = FALSE)

text_by_lang <- list(
  en = list(
    abbr = setNames(codes, codes),
    long = obj$long_names,
    com  = c("AI readiness (MAIRS-MS)", "EBP competence (EBP-COQ)"),
    ei = "Expected influence (EI)", bei = "Bridge expected influence (BEI)",
    z = "z-score", cases = "Sampled cases",
    corr = "Average correlation\nwith original sample", edge = "Edge weight",
    sample = "Sample", boot_mean = "Bootstrap mean",
    waves = c("Wave 1 (Jun–Jul 2026)", "Wave 2 (Nov–Dec 2026)"), dec = "."),
  es = list(
    abbr = c(COG = "COG", ABI = "HAI", VIS = "VIS", ETH = "ETI",
             ATT = "ACT", SKI = "HPB", KNO = "CON"),
    long = c(COG = "Cognición (IA)", ABI = "Habilidad (IA)", VIS = "Visión (IA)",
             ETH = "Ética (IA)", ATT = "Actitud hacia la PBE", SKI = "Habilidad en PBE",
             KNO = "Conocimiento en PBE"),
    com  = c("Disposición hacia la IA (MAIRS-MS)", "Competencias investigativas (EBP-COQ)"),
    ei = "Influencia esperada (EI)", bei = "Influencia esperada de puente (BEI)",
    z = "Puntuación z", cases = "Porcentaje de casos conservados",
    corr = "Correlación media con\nla muestra original", edge = "Peso de la arista",
    sample = "Muestra", boot_mean = "Media bootstrap",
    waves = c("Ola 1 (junio–julio 2026)", "Ola 2 (noviembre–diciembre 2026)"), dec = ",")
)

# Fixed layout for F1 and F6 (spring layout of the main network)
W0 <- obj$net$graph
set.seed(2026)
L <- qgraph(W0, layout = "spring", DoNotPlot = TRUE)$layout

draw_all <- function(lang) {
  txt <- text_by_lang[[lang]]
  abbr <- txt$abbr
  nodes <- unname(abbr[codes])
  long <- setNames(txt$long[codes], nodes)
  suffix <- if (lang == "en") "" else paste0("_", lang)

  relabel <- function(v) {               # "COG--ABI" -> "COG--HAI"; "ABI" -> "HAI"
    sapply(strsplit(as.character(v), "--", fixed = TRUE), function(p)
      paste(ifelse(p %in% names(abbr), abbr[p], p), collapse = "--"))
  }
  relabel_boot <- function(b) {
    for (tb in c("sampleTable", "bootTable")) {
      for (col in c("node1", "node2", "id")) b[[tb]][[col]] <- relabel(b[[tb]][[col]])
    }
    b$sample$labels <- relabel(b$sample$labels)
    dimnames(b$sample$graph) <- list(b$sample$labels, b$sample$labels)
    b
  }
  boot_np <- relabel_boot(obj$boot_np)
  boot_cd <- relabel_boot(obj$boot_cd)

  groups <- setNames(list(1:4, 5:7), txt$com)
  colours <- c("#F5B041", "#7FB3D5")   # AI = orange, EBP = blue

  save_gg <- function(p, name, w, h) {
    for (ext in c("png", "pdf"))
      ggsave(sprintf("results/figures/%s%s.%s", name, suffix, ext), p,
             width = w, height = h, dpi = 300)
  }
  save_base <- function(name, w, h, draw) {
    png(sprintf("results/figures/%s%s.png", name, suffix), width = w, height = h,
        units = "in", res = 300)
    draw(); dev.off()
    pdf(sprintf("results/figures/%s%s.pdf", name, suffix), width = w, height = h)
    draw(); dev.off()
  }

  # -------------------------------------------------------------------------
  # F1. GGM network
  # -------------------------------------------------------------------------
  draw_net <- function(Wx, title = NULL, vsize = 13, lab_cex = 1.25, elab_cex = 1.35, tcex = 1.1) {
    # Edges with |w| >= 0.05 are labelled (smaller ones are drawn without a label).
    # Labels that would fall on a node are shifted along the edge.
    dimnames(Wx) <- list(nodes, nodes)
    el <- qgraph(Wx, layout = L, cut = 0, DoNotPlot = TRUE)$Edgelist
    lbl <- ifelse(abs(el$weight) >= 0.05,
                  formatC(el$weight, format = "f", digits = 2, decimal.mark = txt$dec), "")
    pos <- rep(0.5, length(lbl))
    pos[nodes[el$from] == "COG" & nodes[el$to] == abbr[["ETH"]]] <- 0.28
    args <- list(Wx, layout = L, groups = groups, color = colours, labels = nodes,
                 theme = "colorblind", vsize = vsize, label.cex = lab_cex, label.scale = FALSE,
                 edge.labels = lbl, edge.label.cex = elab_cex, edge.label.color = "black",
                 edge.label.bg = "white", edge.label.margin = 0.01, edge.label.position = pos,
                 cut = 0, legend = FALSE, mar = c(4, 4, 4, 4))
    if (!is.null(title)) args <- c(args, list(title = title, title.cex = tcex))
    do.call(qgraph, args)
  }
  draw_legend <- function(cex = 0.92) {
    par(mar = c(0, 0, 0, 0)); plot.new()
    ai <- 1:4; eb <- 5:7
    legend(0.00, 0.97, legend = paste0(nodes[ai], ": ", long[nodes[ai]]),
           title = txt$com[1], title.font = 2, title.adj = 0, pch = 21, pt.bg = colours[1],
           pt.cex = 2, cex = cex, bty = "n", y.intersp = 1.15)
    legend(0.53, 0.97, legend = paste0(nodes[eb], ": ", long[nodes[eb]]),
           title = txt$com[2], title.font = 2, title.adj = 0, pch = 21, pt.bg = colours[2],
           pt.cex = 2, cex = cex, bty = "n", y.intersp = 1.15)
  }
  save_base("F1_network", 6.3, 7.4, function() {
    layout(matrix(1:2, ncol = 1), heights = c(5.6, 1.8))
    draw_net(obj$net$graph)
    draw_legend()
  })

  # -------------------------------------------------------------------------
  # F2. Standardized EI and BEI
  # -------------------------------------------------------------------------
  dec_axis <- scales::label_number(accuracy = 0.1, decimal.mark = txt$dec)
  th <- theme_bw(base_size = 14) +
    theme(strip.text = element_text(size = 13, face = "bold"),
          legend.position = "bottom", legend.text = element_text(size = 12))
  f2 <- cent_tab %>%
    transmute(node = unname(abbr[node]), ei = as.numeric(scale(EI)), bei = as.numeric(scale(BEI))) %>%
    pivot_longer(-node) %>%
    mutate(name = factor(name, c("ei", "bei"), c(txt$ei, txt$bei)),
           node = factor(node, levels = rev(nodes))) %>%
    ggplot(aes(value, node, group = 1)) +
    geom_vline(xintercept = 0, colour = "grey70", linetype = 2) +
    geom_path(linewidth = 0.8) + geom_point(size = 3.5) + facet_wrap(~ name) +
    labs(x = txt$z, y = NULL) + th +
    theme(axis.text.y = element_text(size = 13, face = "bold"))
  save_gg(f2, "F2_centrality_EI_BEI", 6.3, 4.2)

  # -------------------------------------------------------------------------
  # F3. Edge accuracy (95% bootstrap intervals)
  # -------------------------------------------------------------------------
  f3 <- plot(boot_np, labels = TRUE, order = "sample") +
    labs(x = txt$edge) + th +
    scale_colour_manual(values = c("black", "darkred"), labels = c(txt$boot_mean, txt$sample)) +
    scale_x_continuous(labels = dec_axis) +
    theme(axis.text.y = element_text(size = 11), legend.title = element_blank(),
          strip.background = element_blank(), strip.text = element_blank())
  save_gg(f3, "F3_edge_accuracy", 6.3, 7.5)

  # -------------------------------------------------------------------------
  # F4. Stability (case-dropping bootstrap) of EI and BEI
  # -------------------------------------------------------------------------
  lab_cd <- c(bridgeExpectedInfluence = txt$bei, expectedInfluence = txt$ei)
  f4 <- plot(boot_cd, statistics = c("expectedInfluence", "bridgeExpectedInfluence")) +
    scale_colour_discrete(labels = lab_cd) + scale_fill_discrete(labels = lab_cd) +
    scale_y_continuous(labels = dec_axis) +
    labs(x = txt$cases, y = txt$corr, colour = NULL, fill = NULL) + th +
    theme(axis.title.y = element_text(size = 12))
  save_gg(f4, "F4_stability_case_dropping", 6.3, 4.6)

  # -------------------------------------------------------------------------
  # F5. Bootstrapped difference tests of edges and EI
  # -------------------------------------------------------------------------
  save_base("F5_edge_differences", 6.3, 6.3, function()
    print(plot(boot_np, "edge", plot = "difference", onlyNonZero = TRUE, order = "sample",
               labels = TRUE) + theme(axis.text = element_text(size = 10))))
  save_base("F5b_EI_differences", 6.3, 5, function()
    print(plot(boot_np, "expectedInfluence", order = "sample", labels = TRUE) +
            theme(axis.text = element_text(size = 13))))

  # -------------------------------------------------------------------------
  # F6. Networks by data-collection wave (NCT); same layout as F1
  # -------------------------------------------------------------------------
  titles <- paste0(txt$waves, ", n = ", c(nrow(obj$net_w1$data), nrow(obj$net_w2$data)))
  save_base("F6_networks_by_wave", 6.3, 5, function() {
    layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(3.3, 1.3))
    draw_net(obj$net_w1$graph, titles[1], vsize = 10.5, lab_cex = 0.85, elab_cex = 1.8, tcex = 0.8)
    draw_net(obj$net_w2$graph, titles[2], vsize = 10.5, lab_cex = 0.85, elab_cex = 1.8, tcex = 0.8)
    draw_legend(cex = 0.75)
  })
  cat("Figures saved in results/figures/ (language:", lang, ")\n")
}

for (lang in LANGUAGES) draw_all(lang)
writeLines(capture.output(sessionInfo()), "results/sessionInfo.txt")
