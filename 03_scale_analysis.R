### Scale Analysis
### Dimension descriptives, intercorrelations, EFA (5 vs 6 factor comparison),
### parallel analysis, factor loadings, item network, reliability

if (!exists("itemdata")) source("01_data_preparation.R")

library(ggplot2)
library(ggrepel)
library(moments)
library(psych)
library(nFactors)
library(igraph)
library(scales)

dimlookup <- data.frame(
  dimid   = names(dimnames_map),
  dimname = unname(dimnames_map),
  stringsAsFactors = FALSE
)

dim_colors <- c(
  "Honesty-Humility"  = "#E07B39",
  "Emotionality"      = "#5B8ED6",
  "Extraversion"      = "#5AAF6A",
  "Agreeableness"     = "#C25FA3",
  "Conscientiousness" = "#E8C43A",
  "Openness"          = "#7B68C8"
)

### ── Dimension descriptive statistics ─────────────────────────────────────────

dimensionstatistics <- (dimensiondata
  %>% group_by(dimid)
  %>% summarise(
    N        = n(),
    M        = mean(score),
    SD       = sd(score),
    Skew     = skewness(score),
    Kurtosis = kurtosis(score),
    MIN      = min(score),
    MAX      = max(score),
    .groups  = "drop"
  )
  %>% left_join(dimlookup, by = "dimid")
)

cat("Dimension statistics:\n")
print(as.data.frame(dimensionstatistics), row.names = FALSE)

### ── Dimension histograms ─────────────────────────────────────────────────────

for (currentdim in dimensions) {
  currentdimname <- dimnames_map[currentdim]

  p <- dimensiondata %>%
    filter(dimid == currentdim) %>%
    ggplot(aes(x = score)) +
    geom_histogram(fill = "#1a0a4a", colour = "white", bins = 40) +
    theme_bw() +
    labs(x = "Sum Score", y = "Frequency") +
    ggtitle(currentdimname)

  ggsave(p, filename = file.path(outputpath, "dimstatistics",
                                  paste0("hist-", currentdim, ".png")),
         width = 6, height = 4)
}

cat("Dimension histograms saved.\n")

### ── Scale intercorrelation heatmap ──────────────────────────────────────────

dimensiondatamatrix <- dimensiondata %>%
  pivot_wider(names_from = dimid, values_from = score) %>%
  select(-userID) %>%
  select(all_of(dimensions))

corrmatrix <- cor(as.matrix(dimensiondatamatrix))

corrdata <- as.data.frame(corrmatrix) %>%
  rownames_to_column("dim1") %>%
  pivot_longer(-dim1, names_to = "dim2", values_to = "corr") %>%
  left_join(dimlookup, by = c("dim1" = "dimid")) %>% rename(Dimension1 = dimname) %>%
  left_join(dimlookup, by = c("dim2" = "dimid")) %>% rename(Dimension2 = dimname) %>%
  mutate(
    Dimension1 = factor(Dimension1, levels = unname(dimnames_map)),
    Dimension2 = factor(Dimension2, levels = rev(unname(dimnames_map)))
  )

corrplot <- ggplot(corrdata, aes(x = Dimension1, y = Dimension2, fill = corr)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", corr)), size = 3.2) +
  scale_fill_gradient2(low = "#2166ac", high = "#b2182b", mid = "white",
                       midpoint = 0, limit = c(-1, 1), name = "r") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 35, vjust = 1, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9),
        axis.title = element_blank()) +
  ggtitle("HEXACO Scale Intercorrelations") +
  coord_fixed()

ggsave(corrplot, filename = file.path(outputpath, "dimstatistics", "dimcorrelation.png"),
       width = 7, height = 6)

cat("Correlation heatmap saved.\n")

### ── Item matrix for FA (subsample for speed) ────────────────────────────────

set.seed(42)
n_fa <- min(nrow(itemdata_wide), 10000)
fa_sample <- itemdata_wide[sample(nrow(itemdata_wide), n_fa), itemcols]

cat(paste0("Running EFA on n = ", n_fa, " (subsample)...\n"))

### ── Parallel analysis & scree ───────────────────────────────────────────────

ev <- eigen(cor(fa_sample))
ap <- parallel(subject = nrow(fa_sample), var = ncol(fa_sample),
               rep = 50, cent = 0.05)
nS <- nScree(x = ev$values, aparallel = ap$eigen$qevpea)

png(file.path(outputpath, "dimstatistics", "scree.png"),
    width = 900, height = 650, res = 120)
plotnScree(nS)
dev.off()

cat("Scree plot saved.\n")

### ── EFA: 5 vs 6 factor comparison ──────────────────────────────────────────
### Core question: is Honesty-Humility a genuine 6th factor or does it collapse
### into Agreeableness (as in the Big Five)?

cat("Fitting 5-factor EFA...\n")
fa5 <- fa(fa_sample, nfactors = 5, rotate = "oblimin", fm = "minres")
cat("Fitting 6-factor EFA...\n")
fa6 <- fa(fa_sample, nfactors = 6, rotate = "oblimin", fm = "minres")

fitcomparison <- data.frame(
  Factors = c(5, 6),
  RMSEA   = c(fa5$RMSEA[1], fa6$RMSEA[1]),
  TLI     = c(fa5$TLI,      fa6$TLI),
  CFI     = c(fa5$CFI,      fa6$CFI),
  BIC     = c(fa5$BIC,      fa6$BIC)
)

cat("\nEFA Fit Comparison (5 vs 6 factors):\n")
print(fitcomparison, row.names = FALSE, digits = 3)

### ── Factor loadings: 6-factor heatmap ──────────────────────────────────────

factor_dim_map6 <- (as.data.frame(unclass(fa6$loadings))
  %>% rownames_to_column("itemid")
  %>% left_join(iteminfo %>% select(itemid, dimid), by = "itemid")
  %>% pivot_longer(cols = starts_with("MR"), names_to = "factor", values_to = "loading")
  %>% group_by(factor, dimid)
  %>% summarise(mean_abs = mean(abs(loading)), .groups = "drop")
  %>% group_by(factor)
  %>% slice_max(mean_abs, n = 1)
  %>% select(factor, mapped_dimid = dimid)
)

factor_label_map6 <- factor_dim_map6 %>%
  mutate(factor_label = dimnames_map[mapped_dimid]) %>%
  select(factor, factor_label, mapped_dimid)

### loadings heatmap: one row per item, grouped by dimension
fcal6_heatmap <- (as.data.frame(unclass(fa6$loadings))
  %>% rownames_to_column("itemid")
  %>% left_join(iteminfo %>% select(itemid, dimid, facetid, index), by = "itemid")
  %>% pivot_longer(cols = starts_with("MR"), names_to = "factor", values_to = "loading")
  %>% left_join(factor_label_map6 %>% select(factor, factor_label), by = "factor")
  %>% arrange(dimid, facetid, index)
  %>% mutate(itemid = factor(itemid, levels = rev(unique(itemid))))
  %>% mutate(factor_label = factor(factor_label,
       levels = unique(factor_label[order(factor)])))
)

heatmap6 <- ggplot(fcal6_heatmap, aes(x = factor_label, y = itemid, fill = loading)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  geom_text(aes(label = ifelse(abs(loading) > 0.25, sprintf("%.2f", loading), "")),
            size = 1.4,
            colour = ifelse(abs(fcal6_heatmap$loading) > 0.4, "white", "grey30")) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b",
                       midpoint = 0, limit = c(-0.7, 0.9),
                       oob = squish, name = "Loading") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 4.5),
        axis.text.x = element_text(size = 8, angle = 20, hjust = 1),
        panel.grid = element_blank()) +
  labs(x = "Factor (6-factor solution)", y = NULL) +
  ggtitle("Factor Loadings Heatmap — 6 Factors (Oblimin)")

ggsave(heatmap6,
       filename = file.path(outputpath, "dimstatistics", "fa_heatmap_6f.png"),
       width = 8, height = 30)

cat("Factor loadings heatmap saved.\n")

### ── Factor loadings scatter plot ───────────────────────────────────────────

fcal6_scatter <- (as.data.frame(unclass(fa6$loadings))
  %>% rownames_to_column("itemid")
  %>% left_join(iteminfo %>% select(itemid, dimid, dimname), by = "itemid")
  %>% pivot_longer(cols = starts_with("MR"), names_to = "factor", values_to = "loading")
  %>% left_join(factor_label_map6, by = "factor")
  %>% mutate(showlabel = (dimid == mapped_dimid))
  %>% mutate(factor_label = factor(factor_label,
       levels = unique(factor_label[order(factor)])))
)

scatter_loadings <- ggplot(fcal6_scatter,
                           aes(x = factor_label, y = loading, colour = dimname)) +
  geom_point(size = 1.5, alpha = 0.7) +
  geom_label_repel(aes(label = ifelse(showlabel, itemid, "")),
                   size = 2, max.overlaps = 15, show.legend = FALSE) +
  scale_colour_manual(values = dim_colors) +
  theme_bw() +
  labs(x = "Factor", y = "Factor Loading", colour = "Dimension") +
  ggtitle("EFA Factor Loadings — 6-Factor Solution (Oblimin)")

ggsave(scatter_loadings,
       filename = file.path(outputpath, "dimstatistics", "fa_loadings.png"),
       width = 14, height = 7)

cat("Factor loadings scatter plot saved.\n")

### ── Item correlation network (dimension level) ──────────────────────────────

dim_corr <- cor(as.matrix(dimensiondatamatrix))
adj <- dim_corr
diag(adj) <- 0

g <- graph_from_adjacency_matrix(abs(adj), mode = "undirected", weighted = TRUE, diag = FALSE)

set.seed(42)
layout_coords <- layout_with_fr(g)

node_df <- data.frame(
  x       = layout_coords[, 1],
  y       = layout_coords[, 2],
  label   = colnames(dim_corr),
  dimname = dimnames_map[colnames(dim_corr)]
)

edges_df <- as_data_frame(g, what = "edges") %>%
  left_join(node_df %>% select(label, x, y), by = c("from" = "label")) %>%
  rename(x_from = x, y_from = y) %>%
  left_join(node_df %>% select(label, x, y), by = c("to" = "label")) %>%
  rename(x_to = x, y_to = y) %>%
  mutate(edge_color = ifelse(weight > 0, "#b2182b", "#2166ac"),
         alpha       = scales::rescale(abs(weight), to = c(0.2, 0.9)))

network_plot <- ggplot() +
  geom_segment(data = edges_df,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to,
                   color = edge_color, alpha = alpha, linewidth = abs(weight)),
               show.legend = FALSE) +
  scale_color_identity() +
  scale_linewidth(range = c(0.5, 4)) +
  geom_point(data = node_df, aes(x = x, y = y, fill = dimname),
             shape = 21, size = 14, color = "white", stroke = 0.5) +
  scale_fill_manual(values = dim_colors) +
  geom_text(data = node_df, aes(x = x, y = y, label = label),
            size = 4, fontface = "bold", color = "white") +
  theme_void() +
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5, size = 13, face = "bold"),
        plot.margin = margin(15, 15, 15, 15)) +
  labs(fill = NULL) +
  ggtitle("HEXACO Dimension Correlation Network")

ggsave(network_plot,
       filename = file.path(outputpath, "dimstatistics", "fa_network.png"),
       width = 9, height = 8)

cat("Network plot saved.\n")

### ── Reliability ──────────────────────────────────────────────────────────────

reltable <- data.frame(dimid = character(), Dimension = character(),
                       N = numeric(), Cronbach = numeric(),
                       Cronbach_st = numeric(), SplitHalf = numeric())

for (currentdim in dimensions) {
  currentdimname <- dimnames_map[currentdim]
  dim_facets     <- facets[[currentdim]]
  dim_itemcols   <- paste0(rep(dim_facets, each = 10), 1:10)

  currentitemdata <- itemdata_wide[, dim_itemcols]

  ca <- psych::alpha(currentitemdata, check.keys = FALSE)
  sh <- splitHalf(currentitemdata)

  reltable <- reltable %>% add_row(
    dimid       = currentdim,
    Dimension   = currentdimname,
    N           = nrow(currentitemdata),
    Cronbach    = ca$total$raw_alpha,
    Cronbach_st = ca$total$std.alpha,
    SplitHalf   = sh$maxrb
  )
}

cat("\nReliability:\n")
print(as.data.frame(reltable), row.names = FALSE)

reltable_long <- reltable %>%
  pivot_longer(c(Cronbach, Cronbach_st, SplitHalf),
               names_to = "Typ", values_to = "rel") %>%
  mutate(Dimension = factor(Dimension, levels = unname(dimnames_map)))

relplot <- ggplot(reltable_long, aes(x = Dimension, y = rel, colour = Typ)) +
  geom_point(size = 3.5) +
  theme_bw() +
  scale_y_continuous(breaks = seq(0.1, 1, 0.1), limits = c(0.1, 1)) +
  scale_colour_discrete(labels = c(Cronbach    = "Cronbach's α",
                                   Cronbach_st = "Cronbach's α (std.)",
                                   SplitHalf   = "Split-Half")) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1)) +
  labs(x = NULL, y = "Reliability Coefficient", colour = "Method") +
  ggtitle("Internal Consistency and Split-Half Reliability")

ggsave(relplot, filename = file.path(outputpath, "dimstatistics", "reliability.png"),
       width = 9, height = 5)

cat("Reliability plot saved.\n")
cat("\nAll analyses complete. Outputs in output_data/\n")
