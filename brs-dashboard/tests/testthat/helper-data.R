suppressPackageStartupMessages({
  library(testthat)
  library(dplyr)
  library(tibble)
  library(lubridate)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(shiny)
  library(bslib)
  library(plotly)
})

for (f in list.files("../../R", pattern = "\\.R$", full.names = TRUE)) source(f)

# Five calls: three 911 (units A, B, B) and two transfers (unit C, C).
#  - 1001 -> 1002: different unit, 5 min after 1001 ended  => overlap
#  - 1002 -> 1003: same unit, 150 min later
#  - 1004 -> 1005: same unit, 5 min later
make_fake_ems <- function() {
  starts <- as.POSIXct(c("2024-01-01 08:00:00", "2024-01-01 08:45:00", "2024-01-01 12:00:00",
                         "2024-01-02 10:00:00", "2024-01-02 10:55:00"), tz = "UTC")
  ends   <- as.POSIXct(c("2024-01-01 08:40:00", "2024-01-01 09:30:00", "2024-01-01 12:30:00",
                         "2024-01-02 10:50:00", "2024-01-02 11:40:00"), tz = "UTC")
  fmt <- function(x) format(x, "%m/%d/%Y %H:%M:%S")

  tibble(
    `Dispatch Assigned Incident Number (eResponse.03)` = c(1001, 1002, 1003, 1004, 1005),
    date = starts,
    `Incident Unit Notified By Dispatch Date Time (eTimes.03)` = fmt(starts),
    `Incident Unit Back In Service Date Time (eTimes.13)`      = fmt(ends),
    `Responding Unit Call Sign (eResponse.14)` = c("A", "B", "B", "C", "C"),
    `Dispatch Reason (eDispatch.01)` = c(rep("Sick Person", 3),
                                         rep("Transfer / Interfacility / Palliative Care", 2)),
    `Type of Call (eResponse.05)` = c(rep("911 Response", 3), rep("Interfacility Transport", 2)),
    `EMS Shift (itResponse.005)` = rep("Day Shift", 5),
    total_event_duration = c(40, 45, 30, 50, 45),
    dispatch_destination = c(25, 30, 20, 35, 30),
    ready = c(15, 15, 10, 15, 15),
    mutual_aid = c("NO", "NO", "YES", "NO", "NO")
  )
}

by_id <- function(df, id) {
  df[df[["Dispatch Assigned Incident Number (eResponse.03)"]] == id, ]
}

# A bigger dataset with every column the tabs use, for module smoke tests
make_big_fake_ems <- function(n = 600, seed = 1) {
  set.seed(seed)
  start <- as.POSIXct("2023-01-01 00:00:00", tz = "UTC") + sort(runif(n, 0, 2 * 365 * 86400))
  dur   <- round(runif(n, 20, 140))
  fmt   <- function(x) format(x, "%m/%d/%Y %H:%M:%S")
  pick  <- function(x, p = NULL) sample(x, n, replace = TRUE, prob = p)
  is_tr <- runif(n) < 0.15

  tibble(
    `Dispatch Assigned Incident Number (eResponse.03)` = 100000 + sample.int(n * 2, n) %/% 1.1,
    date = start,
    `Incident Unit Notified By Dispatch Date Time (eTimes.03)` = fmt(start),
    `Incident Unit Back In Service Date Time (eTimes.13)` = fmt(start + dur * 60),
    `Responding Unit Call Sign (eResponse.14)` = pick(c("M1", "M2", "M3", "A1")),
    `Dispatch Reason (eDispatch.01)` = if_else(is_tr, "Transfer / Interfacility / Palliative Care",
                                               pick(c("Sick Person", "Chest Pain", "Fall", "Breathing Problem", "Unknown"))),
    `Primary Symptom (eSituation.09)` = pick(c("Pain", "Dyspnea", "Weakness", NA)),
    `Response Type Of Service Requested With Code (eResponse.05)` = pick(c("Emergency Response", "Non-Emergency")),
    `Type of Call (eResponse.05)` = if_else(is_tr, "Interfacility Transport", "911 Response"),
    `EMS Shift (itResponse.005)` = pick(c("Day Shift", "Night Shift")),
    `Crew Disposition (3.4=itDisposition.101/3.5=eDisposition.29)` = pick(c("Treated", "Refused")),
    `Transport Disposition (3.4=itDisposition.102/3.5=eDisposition.30)` = pick(c("Transported", "Not Transported")),
    `Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)` = pick(c("Patient Treated", "Cancelled")),
    `Primary Type Of Service (dAgency.09)` = pick(c("ALS", "BLS")),
    `Incident Location Type (eScene.09)` = pick(c("Home", "Street", "Nursing Home")),
    `Incident City Name (eScene.17)` = pick(c("Springfield", "Shelbyville", "Ogdenville")),
    `Disposition Destination Type Of Facility` = pick(c("Hospital", "Nursing Home")),
    `Disposition Destination Full Address` = pick(paste(1:8, "Main St"), c(5, 4, 3, 2, 1, 1, 1, 1) / 18),
    `Disposition Destination City Name (eDisposition.04)` = pick(c("Springfield", "Shelbyville", "Capital City")),
    `Incident Street Address (eScene.15)` = paste(pick(100:999), "Elm St"),
    `Patient EMS Patient ID (ePatient.01)` = paste0("P", pick(1000:9999)),
    `Patient Care Report Narrative (eNarrative.01)` = "Pt found seated.\nVitals stable. Transported without incident.",
    total_event_duration = dur,
    dispatch_destination = round(dur * 0.6),
    ready = round(dur * 0.2),
    mutual_aid = pick(c("YES", "NO"), c(0.12, 0.88))
  )
}
