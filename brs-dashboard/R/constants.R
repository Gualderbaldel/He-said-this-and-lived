# R/constants.R ---------------------------------------------------------------
# Everything that used to be copy-pasted across the app lives here, once.

app_theme <- bslib::bs_theme(
  version = 5,
  bg = "#F4F6F8",
  fg = "#1F2933",
  primary = "#00538F",
  secondary = "#C44E52",
  success = "#00538F",
  warning = "#C44E52",
  danger = "#C44E52",
  info = "#00538F",
  base_font = bslib::font_google("Helvetica", local = FALSE),
  heading_font = bslib::font_google("Helvetica", local = FALSE),
  code_font = c("Menlo", "Consolas", "monospace"),
  "border-radius" = "0.6rem"
)
# Further styling lives in www/styles.css

# Search tab: set to FALSE to hide patient ID and the care-report narrative.
# These fields are PHI; decide who should see them before sharing the app.
SHOW_PHI <- TRUE

# Interval columns that already exist in your data (minutes).
# Names are what the app displays; values are the column names.
# To add an interval (e.g. response time), create the column in your own logic,
# then add one line here and it appears in the Event table and Destinations chart.
INTERVAL_COLS <- c(
  "Total event duration"    = "total_event_duration",
  "Dispatch to destination" = "dispatch_destination",
  "Dispatch to scene" = "to_scene",
  "Scene to destination" = "patient_destination",
  "Unit reset (ready)"      = "ready"
)

# Columns added by prep_ems() (they're expected to have NAs, so the Data
# Quality tab leaves them out of the missing-value chart)
DERIVED_COLS <- c(
  "day", "notified", "back_in_service", "is_transfer", "mutual_aid",
  "calls_earlier_today", "calls_today",
  "total_event_duration", "to_scene", "patient_destination", "ready",
  "prev_total_event_duration", "prev_to_scene", "prev_patient_destination", "prev_ready",
  "gap_since_last_call", "same_unit_as_last", "isBeforeOverlap", "isBeforeTurnover"
)

# Calls whose "Type of Call" marks them as transfers
TRANSFER_TYPES <- c(
  "Other Routine Medical Transport",
  "Interfacility Transport Hospital to Hospital",
  "Medical Transport",
  "Interfacility Transport",
  "Interfacility Transport (Routine)",
  "Hospital to Non-Hospital Facility Transfer"
)

TRANSFER_DISPATCH_REASON <- "Transfer / Interfacility / Palliative Care"
TRANSFER_SHIFT           <- "Transfer Shift"

# Overlap definition: a call "overlaps" if a *different* unit was sent within
# this many minutes of the previous call's unit going back in service
OVERLAP_MINUTES <- 10

# "Fill by" choices, defined once. Each tab picks the version it needs.
FILL_CHOICES <- c(
  "Dispatch Reason (eDispatch.01)",
  "Primary Symptom (eSituation.09)",
  "Response Type Of Service Requested With Code (eResponse.05)",
  "Type of Call (eResponse.05)",
  "EMS Shift (itResponse.005)",
  "Crew Disposition (3.4=itDisposition.101/3.5=eDisposition.29)",
  "Transport Disposition (3.4=itDisposition.102/3.5=eDisposition.30)",
  "Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)",
  "Primary Type Of Service (dAgency.09)",
  "Incident Location Type (eScene.09)",
  "Incident City Name (eScene.17)",
  "Disposition Destination Type Of Facility",
  "Responding Unit Call Sign (eResponse.14)"
)

FILL_CHOICES_DEST  <- c("None", FILL_CHOICES)
FILL_CHOICES_MA    <- c("None", FILL_CHOICES)
FILL_CHOICES_T   <- c("None", FILL_CHOICES)
FILL_CHOICES_EVENT <- c(
  "None",
  "Disposition Destination Full Address",
  "Disposition Destination City Name (eDisposition.04)",
  FILL_CHOICES
)

# Columns that hold identifiers: always read as text so "123456789" == "123456789"
ID_COLS <- c(
  "Dispatch Assigned Incident Number (eResponse.03)",
  "Patient EMS Patient ID (ePatient.01)"
)

# Duration columns (minutes) that the app expects to already exist
DURATION_COLS <- c("total_event_duration", "dispatch_destination", "to_scene", "patient_destination", "ready")

# Upload is rejected if any of these are missing
REQUIRED_COLS <- c(
  "Incident Date Time",
  "Incident City Name (eScene.17)",
  "Dispatch Assigned Incident Number (eResponse.03)",
  "Dispatch Reason (eDispatch.01)",
  "Type of Call (eResponse.05)",
  "EMS Shift (itResponse.005)",
  "Responding Unit Call Sign (eResponse.14)",
  "Incident Unit Notified By Dispatch Date Time (eTimes.03)",
  "Incident Unit Back In Service Date Time (eTimes.13)"
)

SERVICE_AREA_CITIES <- c("Monkton Boro", "Monkton", "New Haven",
                         "Starksboro", "Lincoln", "Bristol")

# Upload is accepted without these, but the related charts will be empty
OPTIONAL_COLS <- unique(c(
  FILL_CHOICES_EVENT,
  "Incident Street Address (eScene.15)",
  "Patient EMS Patient ID (ePatient.01)",
  "Patient Care Report Narrative (eNarrative.01)"
))

ADDRESS_COL    <- "Incident Street Address (eScene.15)"
CITY_COL       <- "Incident City Name (eScene.17)"
DEFAULT_STATE  <- "VT"                          # appended to addresses before geocoding
GEOCODE_LOOKUP <- "data/geocode_lookup.rds"
MAP_DIGITS     <- 3   


COORD_BOUNDS <- list(lat = c(41, 47), lng = c(-76, -69))   # New England + NY, for border mutual aid
# "Incident City Name (eScene.17)" -> "Incident City Name"
pretty_label <- function(x) stringr::str_remove(x, " \\(.*\\)")



COLS <- c(
  "Incident Unit Arrived On Scene Date Time (eTimes.06)",
  "Incident Location Type (eScene.09)",
  "Incident Street Address (eScene.15)",
  "Dispatch Reason (eDispatch.01)",
  "Primary Symptom (eSituation.09)",
  "Type of Call (eResponse.05)",
  "Response Type Of Service Requested With Code (eResponse.05)",
  "Capability of Unit (eResponse.07)",
  "Agency Name (dAgency.03)",
  "Primary Type Of Service (dAgency.09)",
  "Incident Date Time",
  "Scene GPS Latitude Encoded (eScene.11)",
  "Scene GPS Longitude Encoded (eScene.11)",
  "Dispatch Assigned Incident Number (eResponse.03)",
  "Response Level Of Care Of This Unit Code (3.4=eResponse.15/3.5=itResponse.115)",
  "Incident Patient Arrived At Destination To Unit Back In Service In HHMMSS",
  "Incident Unit Arrived At Patient To Patient Arrived At Destination In HHMMSS",
  "Incident Unit Arrived On Scene To Patient Arrived At Destination In HHMMSS",
  "Incident Date - Day Name",
  "Incident City Name (eScene.17)",
  "Incident State Name (eScene.18)",
  "EMS Shift (itResponse.005)",
  "Patient Age In Years (ePatient.15)",
  "Patient EMS Patient ID (ePatient.01)",
  "Incident Patient Arrived At Destination Date Time (eTimes.11)",
  "Incident EMS Call Completed Date Time (eTimes.16)",
  "Incident Unit Notified By Dispatch Date Time (eTimes.03)",
  "Incident Unit Back In Service Date Time (eTimes.13)",
  "Patient Care Report Narrative (eNarrative.01)",
  "Crew Disposition (3.4=itDisposition.101/3.5=eDisposition.29)",
  "Transport Disposition (3.4=itDisposition.102/3.5=eDisposition.30)",
  "Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)",
  "Initial Patient Acuity (eSituation.13)",
  "Final Patient Acuity (eDisposition.19)",
  "Disposition Destination City Name (eDisposition.04)",
  "Disposition Destination Full Address",
  "Disposition Destination Type Of Facility",
  "Responding Unit Call Sign (eResponse.14)",
  "Service Use - Response Number (eResponse.04)",
  "Incident ID (itRecord.001)",
  "Incident Date",
  "Incident Actual Time"
)