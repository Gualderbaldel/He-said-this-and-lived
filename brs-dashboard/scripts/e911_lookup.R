library(dplyr)
source("R/constants.R"); source("R/prep.R"); source("R/e911.R")

# ---- EDIT THESE ----------------------------------------------------------------------
e911_path   <- "data/vt-e911-address-points.parquet"
STREET_COLS <- c("Add_Number", "St_Name", "St_PosTyp")   # one column, or c("<number>", "<street name>") to paste together
TOWN_COL    <- "Inc_Muni"    # must spell towns like "Incident City Name"
raw_path    <- "[DATA PATH]" # your calls, only used to report the match rate
# ---------------------------------------------------------------------------------------

e911 <- sfarrow::st_read_parquet(e911_path)
message("Columns in the E911 file:\n  ", paste(names(e911), collapse = ", "))
stopifnot("STREET_COLS / TOWN_COL don't match the columns listed above" =
            all(c(STREET_COLS, TOWN_COL) %in% names(e911)),
          "Expected point geometries" = all(sf::st_geometry_type(e911) == "POINT"))

pts <- sf::st_drop_geometry(e911) |>
  mutate(
    lng = as.numeric(Longitude),
    lat = as.numeric(Latitude)
  )

lookup <- build_e911_lookup(pts, STREET_COLS, TOWN_COL)
message(nrow(lookup), " distinct addresses; ", sum(lookup$spread_m > 250),
        " have points more than 250 m apart")

# ---- How well does it match YOUR calls? ------------------------------------------------
raw <- if (tolower(tools::file_ext(raw_path)) == "rds") readRDS(raw_path) else read_ems_csv(raw_path)
chk <- tibble(city = raw[[CITY_COL]], key = address_key(raw[[ADDRESS_COL]], raw[[CITY_COL]])) |>
  filter(!is.na(key)) |> mutate(matched = key %in% lookup$address_key)

cat(sprintf("\nMatched %.1f%% of %s calls with a street address and city\n",
            100 * mean(chk$matched), format(nrow(chk), big.mark = ",")))
print(chk |> group_by(city) |> summarise(calls = n(), match_pct = round(100 * mean(matched), 1)) |>
        filter(calls >= 20) |> arrange(match_pct), n = 20)
cat("\nMost common UNMATCHED addresses (stay local, these are PHI):\n")
print(chk |> filter(!matched) |> count(key, sort = TRUE), n = 150)

dir.create("data", showWarnings = FALSE)
saveRDS(lookup, GEOCODE_LOOKUP)

