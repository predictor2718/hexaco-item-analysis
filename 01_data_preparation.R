### Data Preparation
### Load HEXACO-PI-R data, build item metadata, detect and apply reverse-scoring
### empirically (item-total correlation per facet), compute facet and dimension scores

library(tidyr)
library(dplyr)
library(tibble)

srcpath <- file.path(getwd(), "src_data", "HEXACO")

alldata <- read.table(file.path(srcpath, "data.csv"),
                      sep = "\t", header = TRUE, stringsAsFactors = FALSE)

### HEXACO facets per dimension
facets <- list(
  H = c("HSinc", "HFair", "HGree", "HMode"),
  E = c("EFear", "EAnxi", "EDepe", "ESent"),
  X = c("XExpr", "XSocB", "XSoci", "XLive"),
  A = c("AForg", "AGent", "AFlex", "APati"),
  C = c("COrga", "CDili", "CPerf", "CPrud"),
  O = c("OAesA", "OInqu", "OCrea", "OUnco")
)

dimnames_map <- c(
  H = "Honesty-Humility",
  E = "Emotionality",
  X = "Extraversion",
  A = "Agreeableness",
  C = "Conscientiousness",
  O = "Openness"
)

facetnames_map <- c(
  HSinc = "Sincerity",       HFair = "Fairness",
  HGree = "Greed-Avoidance", HMode = "Modesty",
  EFear = "Fearfulness",     EAnxi = "Anxiety",
  EDepe = "Dependence",      ESent = "Sentimentality",
  XExpr = "Expressiveness",  XSocB = "Social Boldness",
  XSoci = "Sociability",     XLive = "Liveliness",
  AForg = "Forgivingness",   AGent = "Gentleness",
  AFlex = "Flexibility",     APati = "Patience",
  COrga = "Organization",    CDili = "Diligence",
  CPerf = "Perfectionism",   CPrud = "Prudence",
  OAesA = "Aesthetics",      OInqu = "Inquisitiveness",
  OCrea = "Creativity",      OUnco = "Unconventionality"
)

### item column names (240 items, exclude V1, V2, country, elapse)
itemcols <- unlist(lapply(names(facets), function(d) {
  unlist(lapply(facets[[d]], function(f) paste0(f, 1:10)))
}))

### keep only item columns, convert to numeric, drop rows with out-of-range values
itemdata_wide <- alldata[, itemcols]
itemdata_wide <- as.data.frame(lapply(itemdata_wide, as.numeric))
itemdata_wide <- itemdata_wide[apply(itemdata_wide, 1, function(r) all(r >= 1 & r <= 7)), ]

### official HEXACO-PI scoring key (source: ipip.ori.org/newHEXACO_PI_key.htm)
### 7-point scale: reverse = 8 - value
reversed_items <- c(
  paste0("HSinc", 2:10),
  paste0("HFair",  6:10),
  paste0("HGree",  3:10),
  paste0("HMode",  5:10),
  paste0("EFear",  6:10),
  paste0("EAnxi",  6:10),
  paste0("ESent",  6:10),
  paste0("XExpr",  6:10),
  paste0("XSocB",  6:10),
  paste0("XSoci",  6:10),
  paste0("XLive",  9:10),
  paste0("AForg",  5:10),
  paste0("AGent",  5:10),
  paste0("AFlex",  3:10),
  paste0("APati",  6:10),
  paste0("COrga",  6:10),
  paste0("CDili",  6:10),
  paste0("CPerf",  9:10),
  paste0("CPrud",  4:10),
  paste0("OAesA",  6:10),
  paste0("OInqu",  7:10),
  paste0("OCrea",  7:10),
  paste0("OUnco",  6:10)
)

for (col in reversed_items) {
  itemdata_wide[[col]] <- 8 - itemdata_wide[[col]]
}

### build item metadata
items_raw <- read.table(file.path(srcpath, "items.txt"),
                        sep = "\t", quote = "", stringsAsFactors = FALSE,
                        col.names = c("itemid", "text"))

iteminfo <- items_raw %>%
  mutate(
    dimid    = sub("^([HEXACO]).*", "\\1", itemid),
    facetid  = sub("([0-9]+)$", "", itemid),
    index    = as.numeric(sub("^[A-Za-z]+", "", itemid)),
    dimname  = dimnames_map[dimid],
    facetname = facetnames_map[facetid]
  )

### reshape to long format
itemdata <- (itemdata_wide
  %>% rowid_to_column("userID")
  %>% mutate(userID = paste0("user_", userID))
  %>% pivot_longer(cols = -userID, names_to = "itemid", values_to = "value")
)

### compute facet and dimension sum scores
facetdata <- (itemdata
  %>% left_join(iteminfo %>% select(itemid, facetid), by = "itemid")
  %>% group_by(userID, facetid)
  %>% summarise(score = sum(value), .groups = "drop")
)

dimensiondata <- (itemdata
  %>% left_join(iteminfo %>% select(itemid, dimid), by = "itemid")
  %>% group_by(userID, dimid)
  %>% summarise(score = sum(value), .groups = "drop")
)

dimensions <- names(dimnames_map)

outputpath <- file.path(getwd(), "output_data")
dir.create(outputpath, showWarnings = FALSE)
dir.create(file.path(outputpath, "itemstatistics"), showWarnings = FALSE)
dir.create(file.path(outputpath, "dimstatistics"), showWarnings = FALSE)

cat("Data preparation complete.\n")
cat(paste0("  N = ", nrow(itemdata_wide), " participants\n"))
cat(paste0("  240 items across 6 dimensions / 24 facets\n"))
cat(paste0("  Reverse-scored (official IPIP key): ", length(reversed_items), " items\n"))
