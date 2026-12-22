# scripts/make_sample.R -------------------------------------------------------
# Makes data/sample.rds: the most recent N days of calls from your big file.
# A time window (not random rows) keeps call sequences intact, so the lag/lead
# features computed in prep_ems() mean something on the sample.
#
# Run from the project root:  source("scripts/make_sample.R")

source("R/constants.R")
source("R/prep.R")

full_path <- "your_big_file.csv"   # <-- edit
days      <- 60
scrub_phi <- TRUE                  # blank patient ID + narrative in the sample

raw <- if (tolower(tools::file_ext(full_path)) == "rds") {
  readRDS(full_path)
} else {
  read_ems_csv(full_path)
}

d      <- to_datetime(raw$date)
cutoff <- max(d, na.rm = TRUE) - lubridate::days(days)
sample <- raw[!is.na(d) & d >= cutoff, ]

if (scrub_phi) {
  for (col in c("Patient EMS Patient ID (ePatient.01)",
                "Patient Care Report Narrative (eNarrative.01)")) {
    if (col %in% names(sample)) sample[[col]] <- NA
  }
}

dir.create("data", showWarnings = FALSE)
saveRDS(sample, "data/sample.rds")
message("Saved ", nrow(sample), " rows to data/sample.rds")
