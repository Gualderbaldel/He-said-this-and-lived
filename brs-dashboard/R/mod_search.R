
# R/mod_search.R ---------------------------------------------------------------------------
# Looks up one incident in the FULL dataset (ignores sidebar filters).

INCIDENT_COL <- "Dispatch Assigned Incident Number (eResponse.03)"


# Helper functions -------------------------------------------------------------------------

# First non-missing value of a column across an incident's rows
first_val <- function(r, col) {
  if (!col %in% names(r)) return(NA_character_)
  
  x <- r[[col]]
  
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  as.character(x[[1]])
}


# Safely retrieve an entire column
get_col <- function(r, col) {
  if (col %in% names(r)) {
    r[[col]]
  } else {
    rep(NA, nrow(r))
  }
}


# Maximum numeric value in a column
max_val <- function(r, col) {
  if (!col %in% names(r)) return(NA_real_)
  
  x <- suppressWarnings(as.numeric(r[[col]]))
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    NA_real_
  } else {
    max(x)
  }
}


# Display a field with a fallback dash
field <- function(label, value) {
  
  if (is.null(value) || length(value) == 0) {
    value <- NA_character_
  }
  
  value <- iconv(
    as.character(value[1]),
    from = "",
    to = "UTF-8",
    sub = ""
  )
  
  missing <- is.na(value) || !nzchar(trimws(value))
  
  div(
    class = "field",
    div(class = "field-label", label),
    div(
      class = "field-value",
      if (missing) "\u2014" else value
    )
  )
}


# Format durations
format_duration <- function(x) {
  if (length(x) == 0 || is.na(x) || !is.finite(x)) {
    return(NA_character_)
  }
  
  paste(round(x), "minutes")
}


# UI ---------------------------------------------------------------------------------------

mod_search_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    
    card(
      card_header("Incident Search"),
      
      card_body(
        layout_columns(
          col_widths = c(9, 3),
          
          textInput(
            ns("incident"),
            NULL,
            placeholder = "Incident number, e.g. 12-3456",
            width = "100%"
          ),
          
          actionButton(
            ns("go"),
            "Search Incidents",
            icon = icon("magnifying-glass"),
            class = "btn-primary",
            width = "100%"
          )
        )
      )
    ),
    
    uiOutput(ns("details"))
  )
}


# Server -----------------------------------------------------------------------------------

mod_search_server <- function(id, master) {
  
  moduleServer(id, function(input, output, session) {
    
    # Search the full dataset when the button is clicked
    result <- eventReactive(input$go, {
      
      dat <- master()
      
      validate(
        need(
          !is.null(dat),
          "Upload a dataset in the sidebar to begin."
        ),
        
        need(
          INCIDENT_COL %in% names(dat),
          "The uploaded dataset is missing the incident number column."
        )
      )
      
      term <- trimws(input$incident)
      
      validate(
        need(
          nzchar(term),
          "Enter an incident number to search."
        )
      )
      
      ids <- as.character(dat[[INCIDENT_COL]])
      
      matches <- which(
        !is.na(ids) & ids == term
      )
      
      message("Searching for: ", term)
      message("Dataset rows: ", nrow(dat))
      message("Matching rows: ", length(matches))
      message("Columns available: ", ncol(dat))
      
      list(
        term = term,
        rows = dat[matches, , drop = FALSE]
      )
      
    })
    
    
    # Responding units table ---------------------------------------------------------------
    
    output$units <- renderTable({
      
      res <- result()
      r <- res$rows
      
      if (nrow(r) == 0) {
        return(NULL)
      }
      
      tibble::tibble(
        Unit = get_col(
          r,
          "Responding Unit Call Sign (eResponse.14)"
        ),
        
        Disposition = get_col(
          r,
          "Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)"
        ),
        
        `Event (min)` = get_col(
          r,
          "total_event_duration"
        ),
        
        `To destination (min)` = get_col(
          r,
          "dispatch_destination"
        ),
        
        `Reset (min)` = get_col(
          r,
          "ready"
        )
      )
      
    },
    striped = TRUE,
    width = "100%",
    na = "\u2014",
    digits = 0
    )
    
    
    # Incident details ---------------------------------------------------------------------
    
    output$details <- renderUI({
      
      res <- result()
      r <- res$rows
      
      # No matching incident
      if (nrow(r) == 0) {
        
        return(
          card(
            card_body(
              div(
                class = "empty-state",
                
                paste0(
                  "No incident found for \u201c",
                  res$term,
                  "\u201d. Check the incident number and try again."
                )
              )
            )
          )
        )
        
      }
      
      
      # Helper to retrieve first available value
      v <- function(col) {
        first_val(r, col)
      }
      
      
      # Retrieve narrative safely
      narrative <- v("Patient Care Report Narrative (eNarrative.01)")
      
      if (length(narrative) == 0 || is.na(narrative[1])) {
        narrative <- "No narrative recorded."
      } else {
        
        narrative <- iconv(
          narrative[1],
          from = "",
          to = "UTF-8",
          sub = ""
        )
        
        if (is.na(narrative) || !nzchar(trimws(narrative))) {
          narrative <- "No narrative recorded."
        }
      }
      
      
      # Calculate durations safely
      total_duration <- format_duration(
        max_val(r, "total_event_duration")
      )
      
      destination_duration <- format_duration(
        max_val(r, "dispatch_destination")
      )
      
      
      ns <- session$ns
      
      
      # Build the UI
      tagList(
        
        layout_columns(
          
          col_widths = c(4, 4, 4),
          
          
          # Incident information -----------------------------------------------------------
          
          card(
            card_header("Incident"),
            
            card_body(
              
              field(
                "Incident number",
                res$term
              ),
              
              field(
                "Street address",
                v("Incident Street Address (eScene.15)")
              ),
              
              field(
                "City",
                v("Incident City Name (eScene.17)")
              ),
              
              field(
                "Type of call",
                v("Type of Call (eResponse.05)")
              ),
              
              field(
                "Primary symptom",
                v("Primary Symptom (eSituation.09)")
              ),
              
              if (isTRUE(SHOW_PHI)) {
                field(
                  "Patient ID",
                  v("Patient EMS Patient ID (ePatient.01)")
                )
              }
              
            )
          ),
          
          
          # Destination information --------------------------------------------------------
          
          card(
            card_header("Destination"),
            
            card_body(
              
              field(
                "Destination address",
                v("Disposition Destination Full Address")
              ),
              
              field(
                "Destination city",
                v("Disposition Destination City Name (eDisposition.04)")
              ),
              
              field(
                "Total event duration",
                total_duration
              ),
              
              field(
                "Dispatch to destination",
                destination_duration
              )
              
            )
          ),
          
          
          # Responding units ---------------------------------------------------------------
          
          card(
            card_header(
              paste0("Responding Units (", nrow(r), ")")
            ),
            
            card_body(
              tableOutput(ns("units"))
            )
          )
          
        ),
        
        
        # Patient care narrative -----------------------------------------------------------
        
        if (isTRUE(SHOW_PHI)) {
          
          card(
            card_header("Patient Care Report Narrative"),
            
            card_body(
              div(
                class = "narrative",
                narrative
              )
            )
          )
          
        }
        
      )
      
    })
    
  })
}
