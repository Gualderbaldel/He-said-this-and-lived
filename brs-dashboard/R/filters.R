# R/filters.R -----------------------------------------------------------------
# Cheap row filters. No heavy computation belongs in here.

filter_call_type <- function(df, call_type = c("911", "transfer")) {
  call_type <- match.arg(call_type)
  dplyr::filter(df, is_transfer == (call_type == "transfer"))
}

apply_time_filter <- function(df, mode = c("all", "year", "months"),
                              year = NULL, n_months = NULL) {
  mode <- match.arg(mode)
  if (mode == "all" || nrow(df) == 0) return(df)

  if (mode == "year") {
    stopifnot(!is.null(year))
    return(dplyr::filter(df, lubridate::year(date) == as.integer(year)))
  }

  stopifnot(!is.null(n_months))
  latest <- max(df$date, na.rm = TRUE)
  cutoff <- latest %m-% lubridate::period(n_months, units = "months")
  dplyr::filter(df, date >= cutoff)
}

# Years present in the data, for the year dropdown
year_choices <- function(df) {
  sort(unique(stats::na.omit(lubridate::year(df$date))))
}

# Text for plot titles, defined once instead of pasted into every plot
period_label <- function(mode, year = NULL, n_months = NULL) {
  switch(
    mode,
    all    = "All Time",
    year   = paste("for", year),
    months = paste("for the Past", n_months, "Months"),
    ""
  )
}
