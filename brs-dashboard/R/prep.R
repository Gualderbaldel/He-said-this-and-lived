# R/prep.R --------------------------------------------------------------------
# Runs ONCE per upload. After this, the app only filters rows; it never
# recomputes lags/leads, so moving a sidebar control is cheap.

# Parse a column into POSIXct whatever shape it arrived in --------------------
to_datetime <- function(x) {
  if (inherits(x, "POSIXt")) return(x)
  if (inherits(x, "Date"))   return(as.POSIXct(x))
  lubridate::parse_date_time(
    x,
    orders = c("mdy HMS", "mdy HM", "mdy", "ymd HMS", "ymd HM", "ymd"),
    quiet = TRUE
  )
}

# Duration columns -> plain numeric minutes
to_minutes <- function(x) {
  if (inherits(x, "difftime")) as.numeric(x, units = "mins") else as.numeric(x)
}

# Schema checks ---------------------------------------------------------------
# Stops with a readable message if the file can't work. Otherwise returns
# (invisibly) the optional columns that are absent, so the app can mention them.
validate_schema <- function(df) {
  if (!is.data.frame(df)) {
    stop("The uploaded file does not contain a data frame.", call. = FALSE)
  }
  if (nrow(df) == 0) {
    stop("The uploaded dataset has no rows.", call. = FALSE)
  }
  
  missing <- setdiff(REQUIRED_COLS, names(df))
  if (length(missing)) {
    stop(
      "The uploaded dataset is missing required column(s):\n",
      paste0("  - ", missing, collapse = "\n"),
      call. = FALSE
    )
  }
  
  missing_optional <- setdiff(OPTIONAL_COLS, names(df))
  
  if (length(missing_optional) > 0) {
    message("Missing optional columns: ", paste(missing_optional, collapse = ", "))
  }
}

# Coordinates ---------------------------------------------------------------------
# Street-name clean-up so "12 Main Street Apt 3" and "12 MAIN ST" become the same key.
# Applied to BOTH sides of a match (your calls and the address-point layer).

STREET_ABBREVS <- c(
  # Street types
  "\\bSTREET\\b" = "ST",
  "\\bROAD\\b" = "RD",
  "\\bAVENUE\\b" = "AVE",
  "\\bDRIVE\\b" = "DR",
  "\\bDRIV\\b" = "DR",
  "\\bLANE\\b" = "LN",
  "\\bCOURT\\b" = "CT",
  "\\bCIRCLE\\b" = "CIR",
  "\\bHIGHWAY\\b" = "HWY",
  "\\bROUTE\\b" = "RTE",
  "\\bRT\\b" = "RTE",
  "\\bTURNPIKE\\b" = "TPKE",
  "\\bBOULEVARD\\b" = "BLVD",
  "\\bTERRACE\\b" = "TER",
  "\\bPLACE\\b" = "PL",
  "\\bMOUNTAIN\\b" = "MTN",
  "\\bCENTER\\b" = "CTR",
  
  # Directions
  "\\bNORTH\\b" = "N",
  "\\bSOUTH\\b" = "S",
  "\\bEAST\\b" = "E",
  "\\bWEST\\b" = "W"
)

normalize_street <- function(x) {
  x <- toupper(stringr::str_squish(as.character(x)))
  
  # Remove apartment/unit information
  x <- stringr::str_remove(x, "\\s*#.*$")
  x <- stringr::str_remove(
    x,
    "\\b(APT|UNIT|STE|SUITE|LOT|TRLR|ROOM|RM|FLOOR|FL)\\b.*$"
  )
  
  # Standardize punctuation and abbreviations
  x <- stringr::str_replace_all(x, "[.,']", "")
  x <- stringr::str_replace_all(x, STREET_ABBREVS)
  
  stringr::str_squish(x)
}

normalize_town <- function(x) {
  x <- toupper(stringr::str_squish(as.character(x)))
  
  x <- stringr::str_remove(x, ",\\s*VT$")
  x <- stringr::str_remove(x, "^TOWN OF\\s+")
  x <- stringr::str_remove(x, "^CITY OF\\s+")
  x <- stringr::str_remove(x, "\\s+BORO$")
  x <- stringr::str_squish(x)
  
  x
}

# One normalised text key per address, used to join calls to coordinates.
address_key <- function(street, town) {
  street <- normalize_street(street)
  town <- normalize_town(town)
  
  key <- paste(street, town, sep = ", ")
  
  key[is.na(street) | street == "" |
        is.na(town) | town == ""] <- NA_character_
  
  key
}

read_geocode_lookup <- function(path = GEOCODE_LOOKUP) {
  if (file.exists(path)) readRDS(path) else NULL
}

# Keeps lat/lng if the file already has them; fills the gaps from the lookup.
add_coordinates <- function(df, lookup = load_e911_lookup()) {
  df$address_key <- if (all(c(ADDRESS_COL, CITY_COL) %in% names(df))) {
    address_key(df[[ADDRESS_COL]], df[[CITY_COL]])
  } else NA_character_
  if (!"lat" %in% names(df)) df$lat <- NA_real_
  if (!"lng" %in% names(df)) df$lng <- NA_real_
  
  if (!is.null(lookup) && nrow(lookup) > 0) {
    m    <- match(df$address_key, lookup$address_key)
    fill <- is.na(df$lat) | is.na(df$lng)
    df$lat <- ifelse(fill, lookup$lat[m], df$lat)
    df$lng <- ifelse(fill, lookup$lng[m], df$lng)
  }
  df
}

coords_in_bounds <- function(lat, lng) {
  !is.na(lat) & !is.na(lng) &
    lat >= COORD_BOUNDS$lat[1] & lat <= COORD_BOUNDS$lat[2] &
    lng >= COORD_BOUNDS$lng[1] & lng <= COORD_BOUNDS$lng[2]
}


# Main prep -------------------------------------------------------------------
prep_ems <- function(df) {
  
  lookup <- load_e911_lookup()
  
  df <- df |>
    mutate(
      gps_lat = suppressWarnings(as.numeric(`Scene GPS Latitude Encoded (eScene.11)`)),
      gps_lng = suppressWarnings(as.numeric(`Scene GPS Longitude Encoded (eScene.11)`)),
      gps_ok  = coords_in_bounds(gps_lat, gps_lng),
      lat = if_else(gps_ok, gps_lat, NA_real_),
      lng = if_else(gps_ok, gps_lng, NA_real_)
    ) |>
    select(-gps_lat, -gps_lng, -gps_ok) |>
    add_coordinates(lookup)  
      
  df <- df |>
    dplyr::mutate(
      date = to_datetime(`Incident Date Time`),
      day  = as.Date(date),                       # the ONE date-only column
      dplyr::across(dplyr::any_of(ID_COLS), as.character),
      
      notified = to_datetime(`Incident Unit Notified By Dispatch Date Time (eTimes.03)`),
      at_scene = to_datetime(`Incident Unit Arrived On Scene Date Time (eTimes.06)`),
      patient_at_dest = to_datetime(`Incident Patient Arrived At Destination Date Time (eTimes.11)`),
      back_in_service = to_datetime(`Incident Unit Back In Service Date Time (eTimes.13)`),
      
      total_event_duration = difftime( back_in_service, 
                                       notified, units = "mins"),
      dispatch_destination = difftime( patient_at_dest, 
                                       notified, units = "mins"),
      to_scene = difftime( at_scene, 
                           notified, units = "mins"),
      patient_destination = difftime( patient_at_dest, 
                                      at_scene, units = "mins"),
      ready = difftime( back_in_service, 
                        patient_at_dest, units = "mins"),
      
      dplyr::across(dplyr::any_of(DURATION_COLS), to_minutes),
      
      `EMS Shift (itResponse.005)` = case_when(
        `EMS Shift (itResponse.005)` == "A" ~ "911 Day",
        `EMS Shift (itResponse.005)` == "B" ~ "911 Night",
        `EMS Shift (itResponse.005)` == "Transfer Shift" ~ "Transfer Shift",
        `EMS Shift (itResponse.005)` == "911 Night" ~ "911 Night",
        `EMS Shift (itResponse.005)` == "911 Day" ~ "911 Day",
        `EMS Shift (itResponse.005)` == "No Shift (Second Call/Call-In Transfer)" ~ "No Shift (Second Call/Call-In Transfer)",
        `EMS Shift (itResponse.005)` == "Event/Standby" ~ "Event/Standby",
        `EMS Shift (itResponse.005)` == "No Shift (Second Call)" ~ "No Shift (Second Call)"
      ),
      
      `Disposition Destination Full Address` = `Disposition Destination Full Address` |>
        str_to_upper() |>
        str_replace_all("[[:punct:]]", " ") |>
        str_squish(),
      
      is_transfer = dplyr::coalesce(
        `Dispatch Reason (eDispatch.01)` == TRANSFER_DISPATCH_REASON |
          `Type of Call (eResponse.05)` %in% TRANSFER_TYPES |
          `EMS Shift (itResponse.005)` == TRANSFER_SHIFT,
        FALSE
      ),
      mutual_aid = dplyr::case_when(
        is.na(`Incident City Name (eScene.17)`) ~ NA_character_,
        !(stringr::str_squish(toupper(`Incident City Name (eScene.17)`)) %in% toupper(SERVICE_AREA_CITIES)) &
          dplyr::coalesce(`Dispatch Reason (eDispatch.01)` != TRANSFER_DISPATCH_REASON, FALSE) ~ "YES",
        TRUE ~ "NO"
      )
    ) |>
    # How busy was the day, and where does this call fall in it?
    dplyr::group_by(is_transfer, day) |>
    dplyr::arrange(date, .by_group = TRUE) |>
    dplyr::mutate(
      calls_earlier_today = dplyr::row_number() - 1L,
      calls_today         = dplyr::n()
    ) |>
    # Sequence features, computed separately for 911 and transfer calls
    dplyr::group_by(is_transfer) |>
    dplyr::arrange(date, .by_group = TRUE) |>
    dplyr::mutate(
      prev_total_event_duration = dplyr::lag(total_event_duration),
      prev_to_scene = dplyr::lag(to_scene),
      prev_patient_destination = dplyr::lag(patient_destination),
      prev_ready = dplyr::lag(ready),
      
      gap_since_last_call = as.numeric(
        difftime(notified, dplyr::lag(back_in_service), units = "mins")
      ),
      
      same_unit_as_last = dplyr::case_when(
        is.na(`Responding Unit Call Sign (eResponse.14)`) |
          is.na(dplyr::lag(`Responding Unit Call Sign (eResponse.14)`)) ~ NA_character_,
        `Responding Unit Call Sign (eResponse.14)` ==
          dplyr::lag(`Responding Unit Call Sign (eResponse.14)`) ~ "YES",
        TRUE ~ "NO"
      ),
      
      # "Was the NEXT call sent to a different unit shortly after this one ended?"
      isBeforeOverlap = dplyr::case_when(
        is.na(dplyr::lead(same_unit_as_last)) |
          is.na(dplyr::lead(gap_since_last_call)) ~ NA_character_,
        dplyr::lead(same_unit_as_last) == "NO" &
          dplyr::lead(gap_since_last_call) <= OVERLAP_MINUTES ~ "YES",
        TRUE ~ "NO"
      ),
      
      isBeforeTurnover = dplyr::case_when(
        is.na(dplyr::lead(`Capability of Unit (eResponse.07)`)) |
          is.na(dplyr::lead(gap_since_last_call)) ~ NA_character_,
        dplyr::lead(`Capability of Unit (eResponse.07)`) == "Call Turn Over / Mutual Aid" &
          dplyr::lead(gap_since_last_call) <= OVERLAP_MINUTES ~ "YES",
        TRUE ~ "NO"
      )
    ) |>
    dplyr::ungroup()
  
  return(df)
}

# Load -> validate -> prep ----------------------------------------------------
read_ems_csv <- function(path) {
  header <- names(readr::read_csv(path, n_max = 0, show_col_types = FALSE))
  id_cols <- intersect(ID_COLS, header)
  col_types <- do.call(
    readr::cols,
    c(list(.default = readr::col_guess()),
      stats::setNames(rep(list(readr::col_character()), length(id_cols)), id_cols))
  )
  readr::read_csv(path, col_types = col_types, progress = FALSE)
}

# `name` is the original filename (Shiny's datapath has no extension)
load_ems <- function(path, name = path) {
  ext <- tolower(tools::file_ext(name))
  
  df <- switch(
    ext,
    csv     = read_ems_csv(path),
    rds     = readRDS(path),
    parquet = {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("Reading .parquet files requires the 'arrow' package.", call. = FALSE)
      }
      arrow::read_parquet(path)
    },
    stop("Unsupported file type '.", ext, "'. Upload a .csv, .rds, or .parquet file.",
         call. = FALSE)
  )
  
  missing_optional <- validate_schema(df)
  
  out <- prep_ems(df)
  attr(out, "missing_optional") <- missing_optional
  out
}

