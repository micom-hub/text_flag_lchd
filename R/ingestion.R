# R/ingestion.R

read_source_file <- function(path, extension, sheet = NULL) {
  extension <- tolower(extension)

  data <- switch(
    extension,

    csv = {
      imported <- readr::read_csv(
        file = path,
        col_types = readr::cols(.default = readr::col_character()),
        na = character(),
        trim_ws = FALSE,
        name_repair = "minimal",
        show_col_types = FALSE,
        progress = FALSE,
        skip_empty_rows = FALSE
      )

      if (nrow(readr::problems(imported)) > 0L) {
        stop_import(
          paste(
            "The CSV has structural parsing problems.",
            "Check delimiters, quoted text, and row lengths."
          )
        )
      }

      imported
    },

    xlsx = readxl::read_excel(
      path = path,
      sheet = sheet,
      col_types = "text",
      trim_ws = FALSE,
      .name_repair = "minimal"
    ),

    xls = readxl::read_excel(
      path = path,
      sheet = sheet,
      col_types = "text",
      trim_ws = FALSE,
      .name_repair = "minimal"
    ),

    stop_import("Supported file types are CSV, XLSX, and XLS.")
  )

  if (ncol(data) == 0L) {
    stop_import("The selected file or worksheet contains no columns.")
  }

  if (any(is.na(names(data))) || any(trimws(names(data)) == "")) {
    stop_import(
      "Every source column must have a nonblank header."
    )
  }

  if (anyDuplicated(names(data)) > 0L) {
    stop_import(
      "Source column headers must be unique. Rename duplicate headers first."
    )
  }

  if (nrow(data) == 0L) {
    stop_import("The selected file or worksheet contains no data rows.")
  }

  # Preserve source column names and imported text values.
  tibble::as_tibble(
    data,
    .name_repair = "minimal"
  ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::everything(),
        as.character
      )
    )
}

parse_msss_datetime <- function(x, timezone = DEFAULT_TIMEZONE) {
  x <- clean_optional_text(x)

  result <- as.POSIXct(
    rep(NA_real_, length(x)),
    origin = "1970-01-01",
    tz = timezone
  )

  nonmissing <- which(!is.na(x))

  if (length(nonmissing) == 0L) {
    return(result)
  }

  # Explicit, local-time formats.
  # Offset-bearing timestamps are intentionally not accepted yet.
  formats <- c(
    "%m/%d/%Y %H:%M:%S",
    "%m/%d/%Y %H:%M",
    "%m/%d/%Y",
    "%Y-%m-%d %H:%M:%S",
    "%Y-%m-%d %H:%M",
    "%Y-%m-%d",
    "%Y-%m-%dT%H:%M:%S",
    "%m/%d/%Y %I:%M:%S %p",
    "%m/%d/%Y %I:%M %p"
  )

  parsed <- suppressWarnings(
    lubridate::parse_date_time(
      x[nonmissing],
      orders = formats,
      exact = TRUE,
      tz = timezone,
      quiet = TRUE
    )
  )

  result[nonmissing] <- parsed

  # readxl may expose Excel date cells as numeric serial values
  # when all columns are imported as text.
  #
  # Only attempt serial interpretation for still-unparsed numeric values.
  # Support the common 1900 date system; 1904 workbooks require confirmation.
  still_missing <- which(
    !is.na(x) &
      is.na(result) &
      stringr::str_detect(x, "^\\d{5}(\\.\\d+)?$")
  )

  if (length(still_missing) > 0L) {
    serial <- suppressWarnings(as.numeric(x[still_missing]))

    plausible <- is.finite(serial) &
      serial >= 20000 &
      serial <= 80000

    indices <- still_missing[plausible]

    if (length(indices) > 0L) {
      serial <- serial[plausible]

      date_part <- as.Date(
        floor(serial),
        origin = "1899-12-30"
      )

      # Construct local wall-clock text rather than adding seconds
      # to midnight across a daylight-saving transition.
      seconds <- as.integer(
        round((serial - floor(serial)) * 86400)
      )

      rollover <- seconds >= 86400L
      date_part[rollover] <- date_part[rollover] + 1L
      seconds[rollover] <- 0L

      hour <- seconds %/% 3600L
      minute <- (seconds %% 3600L) %/% 60L
      second <- seconds %% 60L

      datetime_text <- sprintf(
        "%s %02d:%02d:%02d",
        as.character(date_part),
        hour,
        minute,
        second
      )

      result[indices] <- suppressWarnings(
        lubridate::parse_date_time(
          datetime_text,
          orders = "%Y-%m-%d %H:%M:%S",
          exact = TRUE,
          tz = timezone,
          quiet = TRUE
        )
      )
    }
  }

  result
}

normalize_age <- function(
  age,
  units = rep(NA_character_, length(age)),
  interpretation = "years"
) {
  age_text <- clean_optional_text(age)

  valid_numeric <- !is.na(age_text) &
    stringr::str_detect(
      age_text,
      "^[+-]?(\\d+(\\.\\d*)?|\\.\\d+)$"
    )

  number <- rep(NA_real_, length(age_text))

  number[valid_numeric] <- suppressWarnings(
    as.numeric(age_text[valid_numeric])
  )

  unit_text <- clean_optional_text(units) |>
    stringr::str_to_lower()

  if (interpretation == "years") {
    years <- number
    unknown_units <- rep(FALSE, length(number))
  } else {
    multiplier <- dplyr::case_when(
      unit_text %in% c("a", "y", "yr", "yrs", "year", "years") ~ 1,
      unit_text %in% c("m", "mo", "mos", "month", "months") ~ 1 / 12,
      unit_text %in% c("d", "day", "days") ~ 1 / 365.25,
      TRUE ~ NA_real_
    )

    years <- number * multiplier

    unknown_units <- !is.na(age_text) &
      is.na(multiplier)
  }

  implausible <- !is.na(years) &
    (!is.finite(years) | years < 0 | years > 120)

  years[implausible] <- NA_real_

  list(
    years = years,
    invalid_numeric = !is.na(age_text) & is.na(number),
    unknown_units = unknown_units,
    implausible = implausible
  )
}

exact_duplicate_flags <- function(raw) {
  # Hash source rows without changing or deleting them.
  row_hashes <- purrr::map_chr(
    seq_len(nrow(raw)),
    function(row_number) {
      digest::digest(
        as.list(raw[row_number, , drop = FALSE]),
        algo = "sha256"
      )
    }
  )

  duplicated(row_hashes) |
    duplicated(row_hashes, fromLast = TRUE)
}

build_msss_dataset <- function(
  raw,
  mapping,
  file_hash,
  filename,
  sheet = NULL,
  timezone = DEFAULT_TIMEZONE,
  age_interpretation = "years"
) {
  dictionary <- msss_dictionary()
  issues <- empty_issues()

  add_issue <- function(severity, field, affected_rows, message) {
    issues <<- dplyr::bind_rows(
      issues,
      new_issue(
        severity,
        field,
        affected_rows,
        message
      )
    )
  }

  if (!timezone %in% OlsonNames()) {
    add_issue(
      "error",
      "timezone",
      0L,
      "Choose a recognized Olson timezone."
    )
  }

  if (!age_interpretation %in% c("years", "source_units")) {
    add_issue(
      "error",
      "age",
      0L,
      "Choose a supported age interpretation."
    )
  }

  mapping <- as.list(mapping)

  # Complete missing mapping entries.
  for (field in dictionary$field) {
    if (is.null(mapping[[field]])) {
      mapping[[field]] <- ""
    }
  }

  for (field in dictionary$field) {
    column <- mapping[[field]]

    if (
      length(column) != 1L ||
        is.na(column) ||
        (!identical(column, "") && !column %in% names(raw))
    ) {
      add_issue(
        "error",
        field,
        0L,
        "The selected source column is not available."
      )
    }

    required <- dictionary$required[
      match(field, dictionary$field)
    ]

    if (required && identical(column, "")) {
      add_issue(
        "error",
        field,
        nrow(raw),
        "Map a source column for this required field."
      )
    }
  }

  if (has_validation_errors(issues)) {
    return(list(
      ok = FALSE,
      data = NULL,
      issues = issues
    ))
  }

  # Tidyverse indirection: source columns are selected using
  # character names rather than hard-coded column expressions.
  field_value <- function(field) {
    column <- mapping[[field]]

    if (identical(column, "")) {
      return(rep(NA_character_, nrow(raw)))
    }

    raw |>
      dplyr::transmute(
        value = .data[[column]]
      ) |>
      dplyr::pull("value")
  }

  event_source <- field_value("event_datetime")
  event_clean <- clean_optional_text(event_source)

  event_datetime <- parse_msss_datetime(
    event_source,
    timezone
  )

  event_missing <- is.na(event_clean)
  event_invalid <- !event_missing & is.na(event_datetime)

  if (any(event_missing)) {
    add_issue(
      "warning",
      "event_datetime",
      sum(event_missing),
      "Admission timestamps are missing; these rows are retained."
    )
  }

  if (any(event_invalid)) {
    add_issue(
      "warning",
      "event_datetime",
      sum(event_invalid),
      paste(
        "Some admission timestamps could not be parsed.",
        "Check their source formats and timezone assumptions."
      )
    )
  }

  if (all(is.na(event_datetime))) {
    add_issue(
      "error",
      "event_datetime",
      nrow(raw),
      "No admission timestamps could be parsed. Check the mapping and format."
    )
  }

  numeric_datetime <- !is.na(event_clean) &
    stringr::str_detect(
      event_clean,
      "^\\d{5}(\\.\\d+)?$"
    )

  if (any(numeric_datetime & !is.na(event_datetime))) {
    add_issue(
      "warning",
      "event_datetime",
      sum(numeric_datetime & !is.na(event_datetime)),
      paste(
        "Numeric date values were interpreted as Excel serial dates",
        "using the 1900 date system. Confirm this is appropriate."
      )
    )
  }

  age_source <- field_value("age")
  age_clean <- clean_optional_text(age_source)

  age_result <- normalize_age(
    age = age_source,
    units = field_value("age_units"),
    interpretation = age_interpretation
  )

  if (any(is.na(age_clean))) {
    add_issue(
      "warning",
      "age",
      sum(is.na(age_clean)),
      "Age is missing; these rows are retained."
    )
  }

  if (any(age_result$invalid_numeric)) {
    add_issue(
      "warning",
      "age",
      sum(age_result$invalid_numeric),
      "Some age values are not valid numbers."
    )
  }

  if (any(age_result$unknown_units)) {
    add_issue(
      "warning",
      "age_units",
      sum(age_result$unknown_units),
      paste(
        "Some age units are missing or unsupported.",
        "Standardized age is left missing for those rows."
      )
    )
  }

  if (any(age_result$implausible)) {
    add_issue(
      "warning",
      "age",
      sum(age_result$implausible),
      paste(
        "Some standardized ages fall outside 0–120 years.",
        "They are left missing; source values are retained."
      )
    )
  }

  if (all(is.na(age_result$years))) {
    add_issue(
      "warning",
      "age",
      nrow(raw),
      paste(
        "No standardized ages are available.",
        "Age-based exploration will be limited."
      )
    )
  }

  add_issue(
    "info",
    "age",
    nrow(raw),
    if (age_interpretation == "years") {
      paste(
        "The mapped age column is interpreted as years.",
        "Source age units are not applied."
      )
    } else {
      paste(
        "The mapped age column is converted using source age units.",
        "Month/day conversion is approximate."
      )
    }
  )

  zip_fields <- c("home_zip", "reported_zip")

  zip_values <- purrr::map(
    zip_fields,
    function(field) {
      original <- field_value(field)
      cleaned <- clean_optional_text(original)
      standardized <- normalize_zip(original)

      invalid <- !is.na(cleaned) & is.na(standardized)

      if (any(invalid)) {
        add_issue(
          "warning",
          field,
          sum(invalid),
          paste(
            "Some ZIP values are not five-digit ZIPs or ZIP+4 values.",
            "They are not padded or otherwise guessed."
          )
        )
      }

      standardized
    }
  )

  names(zip_values) <- zip_fields

  duplicate_flags <- exact_duplicate_flags(raw)

  if (any(duplicate_flags)) {
    add_issue(
      "warning",
      "source_records",
      sum(duplicate_flags),
      paste(
        "These rows belong to exact duplicate source-row groups.",
        "No rows have been removed."
      )
    )
  }

  optional_fields <- dictionary$field[
    !dictionary$required
  ]

  missing_optional <- optional_fields[
    vapply(
      mapping[optional_fields],
      identical,
      logical(1),
      y = ""
    )
  ]

  if (length(missing_optional) > 0L) {
    add_issue(
      "info",
      "mapping",
      0L,
      paste(
        "Unmapped optional fields:",
        paste(missing_optional, collapse = ", ")
      )
    )
  }

  if (has_validation_errors(issues)) {
    return(list(
      ok = FALSE,
      data = NULL,
      issues = issues
    ))
  }

  source_rows <- seq_len(nrow(raw))
  sheet_key <- if (is.null(sheet)) "CSV" else sheet

  # Stable for the same file bytes + worksheet + imported row position.
  # Not a patient identifier and not stable across edited/re-exported files.
  record_ids <- purrr::map_chr(
    source_rows,
    function(source_row) {
      paste0(
        "msss_",
        digest::digest(
          list(
            file_hash = file_hash,
            sheet = sheet_key,
            source_row = source_row
          ),
          algo = "sha256"
        )
      )
    }
  )

  values <- list(
    source_type = rep("MSSS", nrow(raw)),
    source_row = source_rows,
    event_datetime = event_datetime,
    event_date = as.Date(event_datetime, tz = timezone),
    age_years = age_result$years,
    facility = clean_optional_text(field_value("facility")),
    facility_code = clean_optional_text(field_value("facility_code")),
    complaint = clean_optional_text(field_value("complaint")),
    initial_complaint = clean_optional_text(field_value("initial_complaint")),
    narrative = clean_optional_text(field_value("narrative")),
    diagnosis = clean_optional_text(field_value("diagnosis")),
    encounter_reason = clean_optional_text(field_value("encounter_reason")),
    home_zip = zip_values$home_zip,
    reported_zip = zip_values$reported_zip,
    sex = clean_optional_text(field_value("sex")),
    race = clean_optional_text(field_value("race")),
    ethnicity = clean_optional_text(field_value("ethnicity")),
    exact_duplicate_source_row = duplicate_flags
  )

  # Tidyverse name injection:
  # standardized field names are generated from a named configuration.
  standard <- purrr::reduce(
    names(values),
    function(output, field) {
      dplyr::mutate(
        output,
        !!field := values[[field]]
      )
    },
    .init = tibble::tibble(record_id = record_ids)
  )

  mapping_table <- dictionary |>
    dplyr::select(
      dplyr::all_of(c("field", "label", "required", "description"))
    ) |>
    dplyr::mutate(
      source_column = vapply(
        mapping[.data$field],
        as.character,
        character(1)
      )
    )

  dataset <- list(
    standard = standard,
    raw = raw,

    # Explicit record-to-source-row lookup.
    provenance = tibble::tibble(
      record_id = record_ids,
      file_hash = file_hash,
      worksheet = sheet_key,
      source_row = source_rows
    ),

    mapping = mapping_table,
    issues = issues,

    metadata = list(
      filename = filename,
      file_hash = file_hash,
      worksheet = sheet_key,
      imported_at = Sys.time(),
      source_rows = nrow(raw),
      source_columns = ncol(raw),
      timezone = timezone,
      age_interpretation = age_interpretation,
      schema_version = APP_SCHEMA_VERSION
    )
  )

  list(
    ok = TRUE,
    data = dataset,
    issues = issues
  )
}
