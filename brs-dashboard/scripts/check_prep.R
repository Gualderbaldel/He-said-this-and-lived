# scripts/check_prep.R --------------------------------------------------------
# Run prep on the sample and eyeball the result against your CURRENT app.
# Run from the project root:  source("scripts/check_prep.R")

library(dplyr)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

timing <- system.time(d <- load_ems("data/sample.rds", "sample.rds"))
message("Prepped ", nrow(d), " rows in ", round(timing[["elapsed"]], 2), "s")

cat("\nRows by call type and overlap flag:\n")
print(count(d, is_transfer, isBeforeOverlap))

cat("\nDate range:", format(min(d$date, na.rm = TRUE)), "to", format(max(d$date, na.rm = TRUE)), "\n")
cat("Rows with unparseable date:", sum(is.na(d$date)), "\n")
cat("Rows with no unit-notified time:", sum(is.na(d$notified)), "\n")

miss <- attr(d, "missing_optional")
if (length(miss)) {
  cat("\nOptional columns not in this file (related charts will be empty):\n")
  cat(paste0("  - ", miss), sep = "\n")
}

cat("\nTo compare with the old app: run its 911 branch on the same sample and\n",
    "confirm count(isBeforeOverlap) gives the same YES / NO / NA numbers.\n")
