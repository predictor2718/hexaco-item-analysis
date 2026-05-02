### Setup: install required packages

cat("=== HEXACO Item Analysis Setup ===\n\n")

required_packages <- c(
  "tidyr",
  "dplyr",
  "tibble",
  "moments",
  "ggplot2",
  "ggrepel",
  "scales",
  "psych",
  "nFactors",
  "igraph"
)

cat("Checking and installing required packages...\n")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cat(paste0("  Installing ", pkg, "...\n"))
    install.packages(pkg, repos = "https://cloud.r-project.org")
  } else {
    cat(paste0("  ", pkg, " already installed.\n"))
  }
}

datafile <- file.path(getwd(), "src_data", "HEXACO", "data.csv")
if (!file.exists(datafile)) {
  cat("\n=== DATA DOWNLOAD REQUIRED ===\n")
  cat("Place the HEXACO dataset at src_data/HEXACO/data.csv\n\n")
  cat("Download from:\n")
  cat("  http://openpsychometrics.org/_rawdata/HEXACO.zip\n\n")
  cat("Unzip and move the HEXACO/ folder into src_data/\n")
} else {
  cat(paste0("\nData file found: ", datafile, "\n"))
  cat(paste0("  Size: ", round(file.size(datafile) / 1024 / 1024, 2), " MB\n"))
}

cat("\nSetup complete!\n")
