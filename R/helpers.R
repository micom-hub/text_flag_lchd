# R/helpers.R

APP_SCHEMA_VERSION <- "stage1-1.0.0"
DEFAULT_TIMEZONE <- "America/Detroit"

msss_dictionary <- function() {
  tibble::tibble(
    field = c(
      "event_datetime",
      "age",
      "age_units",
      "facility",
      "facility_code",
      "complaint",
      "initial_complaint",
      "narrative",
      "diagnosis",
      "encounter_reason",
      "home_zip",
      "reported_zip",
      "sex",
      "race",
      "ethnicity"
    ),

    label = c(
      "Admission / encounter date and time",
      "Age",
      "Age units",
      "Facility name",
      "Facility code",
      "Current chief complaint",
      "Initial chief complaint",
      "Clinical narrative",
      "Diagnosis",
      "Encounter reason",
      "Assigned / home ZIP code",
      "Reported ZIP code",
      "Sex / gender",
      "Race",
      "Ethnicity"
    ),

    required = c(
      TRUE,
      TRUE,
      rep(FALSE, 13)
    ),

    description = c(
      "Encounter timestamp; standardized to the selected timezone.",
      "Source age; standardized age_years is calculated from this field.",
      "Used only when the selected age interpretation uses source units.",
      "Facility display name; preserved without cross-source harmonization.",
      "Facility code; preserved as text.",
      "Current complaint; preserved without relevance classification.",
      "Initial complaint; preserved as text.",
      "Clinical narrative; preserved without relevance classification.",
      "Diagnosis text, including any encoded source representation.",
      "Encounter reason text, including any encoded source representation.",
      "ZIP standardized to five digits when a valid format is available.",
      "Reported ZIP standardized separately from the assigned ZIP.",
      "Original source representation; not recoded in Stage 1.",
      "Original source representation; not recoded in Stage 1.",
      "Original source representation; not recoded in Stage 1."
    ),

    candidates = list(
      c("Admitted", "Admission Date", "Admission Date Time"),
      c("Calculated.Age", "Calculated Age", "Reported.Age", "Reported Age"),
      c("Age.Units", "Age Units"),
      c("Provider", "Facility Name", "Facility"),
      c("Facility", "Facility Code"),
      c("Current.Complaint", "Current Complaint", "Chief Complaint"),
      c("Initial.Complaint", "Initial Complaint"),
      c("Clinical.Impression", "Clinical Impression", "Narrative"),
      c("Diagnosis"),
      c("Encounter.Reason", "Encounter Reason"),
      c("Assigned.Zip", "Assigned Zip", "Home ZIP Code"),
      c("Reported.Zip", "Reported Zip"),
      c("Gender", "Sex"),
      c("Race"),
      c("Ethnicity")
    )
  )
}

canonical_column_name <- function(x) {
  x |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]", "")
}

suggest_mapping <- function(columns, dictionary = msss_dictionary()) {
  canonical_columns <- canonical_column_name(columns)

  suggestions <- purrr::map_chr(
    dictionary$candidates,
    function(candidates) {
      # Candidate order expresses preference:
      # e.g., Calculated.Age before Reported.Age.
      for (candidate in candidates) {
        matched <- which(
          canonical_columns == canonical_column_name(candidate)
        )

        if (length(matched) > 0L) {
          return(columns[[matched[[1L]]]])
        }
      }

      ""
    }
  )

  stats::setNames(suggestions, dictionary$field)
}

empty_issues <- function() {
  tibble::tibble(
    severity = character(),
    field = character(),
    affected_rows = integer(),
    message = character()
  )
}

new_issue <- function(severity, field, affected_rows, message) {
  tibble::tibble(
    severity = severity,
    field = field,
    affected_rows = as.integer(affected_rows),
    message = message
  )
}

has_validation_errors <- function(issues) {
  any(issues$severity == "error")
}

clean_optional_text <- function(x) {
  x <- stringr::str_trim(as.character(x))
  x[x == ""] <- NA_character_
  x
}

normalize_zip <- function(x) {
  x <- clean_optional_text(x)

  valid <- !is.na(x) &
    stringr::str_detect(
      x,
      "^\\d{5}(-\\d{4})?$"
    )

  result <- rep(NA_character_, length(x))
  result[valid] <- stringr::str_sub(x[valid], 1L, 5L)

  result
}

pretty_datetime <- function(x, timezone = DEFAULT_TIMEZONE) {
  result <- format(
    x,
    format = "%Y-%m-%d %H:%M:%S",
    tz = timezone
  )

  result[is.na(x)] <- NA_character_
  result
}

safe_error_message <- function(error, fallback) {
  # Only display errors generated deliberately by our own import checks.
  # Do not send arbitrary parser errors or source contents to the browser.
  if (inherits(error, "mi_import_error")) {
    conditionMessage(error)
  } else {
    fallback
  }
}

stop_import <- function(message) {
  error <- structure(
    list(
      message = message,
      call = NULL
    ),
    class = c("mi_import_error", "error", "condition")
  )

  stop(error)
}

# Fixed source compatibility configuration.
#
# Users do not select columns or parsing settings.
# Developers maintain these settings when a source schema changes.

msss_source_config <- function() {
  list(
    source = "MSSS",
    timezone = "America/Detroit",
    age_interpretation = "years",

    mapping = c(
      event_datetime = "Admitted",
      age = "Calculated.Age",
      age_units = "Age.Units",
      facility = "Provider",
      facility_code = "Facility",
      complaint = "Current.Complaint",
      initial_complaint = "Initial.Complaint",
      narrative = "Clinical.Impression",
      diagnosis = "Diagnosis",
      encounter_reason = "Encounter.Reason",
      home_zip = "Assigned.Zip",
      reported_zip = "Reported.Zip",
      sex = "Gender",
      race = "Race",
      ethnicity = "Ethnicity"
    )
  )
}

fixed_msss_mapping <- function(columns) {
  config <- msss_source_config()
  dictionary <- msss_dictionary()

  required_fields <- dictionary$field[dictionary$required]

  required_columns <- unname(
    config$mapping[required_fields]
  )

  missing_required <- setdiff(
    required_columns,
    columns
  )

  if (length(missing_required) > 0L) {
    stop_import(
      paste0(
        "This file does not match the supported MSSS structure. ",
        "Missing required columns: ",
        paste(missing_required, collapse = ", "),
        ". Upload the standard MSSS export or contact the app maintainer."
      )
    )
  }

  mapping <- config$mapping

  # Optional fields that are absent remain unmapped.
  # The existing validator will report these as informational messages.
  mapping[!mapping %in% columns] <- ""

  mapping
}
