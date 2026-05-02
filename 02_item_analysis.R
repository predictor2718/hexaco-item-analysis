### Item Analysis
### Item descriptives, corrected item-total correlations, difficulty-discrimination
### plots per facet (24 plots), example item histograms per dimension

if (!exists("itemdata")) source("01_data_preparation.R")

library(ggplot2)
library(ggrepel)
library(scales)

### ── Item statistics ──────────────────────────────────────────────────────────

itemstatistics <- (itemdata
  %>% left_join(iteminfo %>% select(itemid, facetid), by = "itemid")
  %>% group_by(userID, facetid)
  %>% mutate(facetvalue = sum(value))
  %>% ungroup()
  %>% group_by(itemid)
  %>% summarise(
    N       = n(),
    M       = mean(value),
    SD      = sd(value),
    MIN     = min(value),
    MAX     = max(value),
    TotCorr = cor(value, facetvalue - value),
    .groups = "drop"
  )
  %>% mutate(P = M / 7)
)

cat("Item statistics computed (N =", nrow(itemstatistics), "items).\n")

### ── Item histograms: one representative item per dimension ──────────────────

for (currentdim in dimensions) {
  sample_item <- paste0(facets[[currentdim]][1], "1")

  hist_data <- itemdata %>%
    filter(itemid == sample_item) %>%
    group_by(value) %>%
    summarise(N = n(), .groups = "drop") %>%
    mutate(rel = N / sum(N))

  itemcontent <- iteminfo$text[iteminfo$itemid == sample_item]

  p <- ggplot(hist_data) +
    geom_bar(stat = "identity", aes(x = value, y = rel), fill = "#1a0a4a") +
    theme_bw() +
    labs(x = "Response", y = "Relative Frequency") +
    scale_y_continuous(labels = percent_format()) +
    scale_x_continuous(breaks = 1:7,
                       labels = c("1\nStrongly\nDisagree", "2", "3", "4\nNeutral",
                                  "5", "6", "7\nStrongly\nAgree")) +
    ggtitle(paste0(sample_item, ": ", itemcontent))

  ggsave(p, filename = file.path(outputpath, "itemstatistics",
                                  paste0("hist-", currentdim, ".png")),
         width = 8, height = 4)
}

cat("Item histograms saved.\n")

### ── Difficulty-discrimination plots per facet ───────────────────────────────

quadY <- function(a, x) a * x^2 + (-a) * x

quadReg <- function(x, y, amin = -4, amax = -0.01, h = 0.01) {
  possible_as <- seq(amin, amax, h)
  errors <- sapply(possible_as, function(a) mean((y - quadY(a, x))^2))
  possible_as[which.min(errors)]
}

all_facets <- unlist(facets)

for (currentfacet in all_facets) {
  currentfacetname <- facetnames_map[currentfacet]
  currentdim       <- sub("^([HEXACO]).*", "\\1", currentfacet)
  currentdimname   <- dimnames_map[currentdim]

  currentfacetdata <- (itemstatistics
    %>% left_join(iteminfo %>% select(itemid, facetid), by = "itemid")
    %>% filter(facetid == currentfacet)
    %>% select(itemid, P, TotCorr)
  )

  if (nrow(currentfacetdata) < 2) next

  paraLine <- data.frame(x = seq(0, 1, 0.01))
  a_fit    <- tryCatch(quadReg(currentfacetdata$P, currentfacetdata$TotCorr),
                       error = function(e) -1)
  paraLine$y <- quadY(a_fit, paraLine$x)

  p <- ggplot(currentfacetdata, aes(x = P, y = TotCorr)) +
    geom_line(data = paraLine, aes(x = x, y = y), color = "#4CAF50", linewidth = 0.8) +
    geom_point(size = 2.5) +
    geom_label_repel(aes(label = itemid), size = 2.8, max.overlaps = 20) +
    theme_bw() +
    labs(x = "Item Difficulty (P)", y = "Corrected Item-Total Correlation") +
    ggtitle(paste0(currentdimname, " — ", currentfacetname, " (", currentfacet, ")"))

  ggsave(p, filename = file.path(outputpath, "itemstatistics",
                                  paste0("totCorr-", currentfacet, ".png")),
         width = 7, height = 5)
}

cat("Difficulty-discrimination plots saved (24 facets).\n")
