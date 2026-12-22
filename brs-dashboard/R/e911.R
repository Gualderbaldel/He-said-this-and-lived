build_e911_lookup <- function(pts, street_cols, town_col) {
  parts <- lapply(street_cols, function(cn) {
    v <- as.character(pts[[cn]]); v[is.na(v)] <- ""; v
  })
  street <- stringr::str_squish(do.call(paste, c(parts, sep = " ")))
  
  tibble::tibble(address_key = address_key(street, pts[[town_col]]),
                 lat = pts$lat, lng = pts$lng) |>
    dplyr::filter(!is.na(address_key), !is.na(lat), !is.na(lng)) |>
    dplyr::group_by(address_key) |>
    dplyr::summarise(
      n_points = dplyr::n(),
      # rough spread of duplicate points in metres: large = same text, different places
      spread_m = max(diff(range(lat)) * 111320,
                     diff(range(lng)) * 111320 * cos(stats::median(lat) * pi / 180)),
      lat = stats::median(lat), lng = stats::median(lng),
      .groups = "drop"
    ) |>
    dplyr::mutate(source = "vt_e911", geocoded_on = Sys.Date())
}