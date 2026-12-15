#load packages
pacman::p_load('jsonlite', 'stringr', 'tibble', 'purrr', 'dplyr', 'readr')

# ---------------------------------------
# 1. Fetch live TfL data
# ---------------------------------------

url <- paste0(
  "https://api.tfl.gov.uk/Line/Mode/",
  "tube,dlr,overground,elizabeth-line,tram/Status"
)

tfl <- jsonlite::fromJSON(
  url,
  simplifyVector = FALSE
)

# ---------------------------------------
# 2. Extract statuses
# ---------------------------------------

statuses <- purrr::map_dfr(tfl, function(x) {
  
  tibble(
    id = x$id,
    status = paste(
      purrr::map_chr(
        x$lineStatuses,
        "statusSeverityDescription"
      ),
      collapse = "; "
    )
  )
  
})

# ---------------------------------------
# 3. Define Flourish line order
# ---------------------------------------

left_lines <- tibble(
  id = c(
    "bakerloo",
    "central",
    "circle",
    "district",
    "hammersmith-city",
    "jubilee",
    "metropolitan",
    "northern",
    "piccadilly",
    "victoria",
    "waterloo-city"
  ),
  
  Line = c(
    "Bakerloo",
    "Central",
    "Circle",
    "District",
    "Hammersmith & City",
    "Jubilee",
    "Metropolitan",
    "Northern",
    "Piccadilly",
    "Victoria",
    "Waterloo & City"
  )
)

right_lines <- tibble(
  id = c(
    "dlr",
    "elizabeth",
    "liberty",
    "lioness",
    "mildmay",
    "suffragette",
    "tram",
    "weaver",
    "windrush"
  ),
  
  Line = c(
    "DLR",
    "Elizabeth Line",
    "Liberty",
    "Lioness",
    "Mildmay",
    "Suffragette",
    "Tram",
    "Weaver",
    "Windrush"
  )
)

# ---------------------------------------
# 4. Match live statuses to lines
# ---------------------------------------

format_status <- function(x) {
  ifelse(
    is.na(x),
    NA_character_,
    stringr::str_to_sentence(x)
  )
}

left <- left_lines %>%
  left_join(statuses, by = "id") %>%
  mutate(status = format_status(status)) %>%
  select(Line, status)

right <- right_lines %>%
  left_join(statuses, by = "id") %>%
  mutate(status = format_status(status)) %>%
  select(Line, status)

# ---------------------------------------
# 5. Combine into Flourish layout
# ---------------------------------------

# Add blank rows to the shorter table
right <- bind_rows(
  right,
  tibble(
    Line = rep("", nrow(left) - nrow(right)),
    status = rep("", nrow(left) - nrow(right))
  )
)

flourish_data <- tibble(
  Line = left$Line,
  Status = left$status,
  Line = right$Line,
  Status = right$status,
  .name_repair = "minimal"
)

# ---------------------------------------
# 6. Validate before publishing
# ---------------------------------------

# Don't publish incomplete data
if (anyNA(flourish_data$Status) ||
    anyNA(flourish_data$Status_2[1:9])) {
  stop("Missing TfL statuses. CSV not updated.")
}

# ---------------------------------------
# 7. Export CSV
# ---------------------------------------

readr::write_csv(
  flourish_data,
  "tfl_line_status.csv"
)

print(flourish_data)
