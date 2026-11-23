# evaluate_ems_joins.R
#
# Configure the paths below, then run the entire script.

# ==================================================================
# 1. USER CONFIGURATION
# ==================================================================

config <- list(
  # Modify the following inputs:

  # =============================
  # Required input files: CSV, XLSX, or XLS.
  msss_path = "data/merged_msss_data.csv",
  ems_path = "data/Biospatial Synthetic Data.xlsx",

  # Output dir
  output_directory = "output/ems_linkage_results",

  # Excel worksheet names or numbers.
  # Leave NULL for CSV files or single-sheet workbooks.
  msss_sheet = NULL,
  ems_sheet = 1,
  crosswalk_sheet = NULL,
  # =============================

  # Leave these ones as is
  facility_crosswalk_path = NULL,

  # Path to the joining implementation provided separately.
  joining_script_path = "R/ems_joining_strategies.R",

  # Candidate limit per timestamp anchor.
  # Exceeding this limit stops that anchor rather than truncating records.
  max_candidate_pairs = 2000000L,

  # Candidate evidence can be large and sensitive.
  # Keep TRUE for the planned exploratory review in the approved environment.
  write_candidate_evidence = TRUE
)


# ==================================================================
# 2. PACKAGE AND CONFIGURATION CHECKS
# ==================================================================

required_packages <- c(
  "readr",
  "readxl",
  "dplyr",
  "tibble",
  "purrr",
  "stringr",
  "lubridate",
  "tidyr"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Install these packages using install.packages() before running: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

required_paths <- c(
  MSSS = config$msss_path,
  EMS = config$ems_path,
  joining_script = config$joining_script_path
)

missing_files <- required_paths[
  !file.exists(required_paths)
]

if (length(missing_files) > 0L) {
  stop(
    "These configured files were not found:\n",
    paste(
      names(missing_files),
      missing_files,
      sep = ": ",
      collapse = "\n"
    ),
    call. = FALSE
  )
}

if (
  !is.null(config$facility_crosswalk_path) &&
    !file.exists(config$facility_crosswalk_path)
) {
  stop(
    "The configured facility crosswalk was not found.",
    call. = FALSE
  )
}

if (
  length(config$max_candidate_pairs) != 1L ||
    !is.numeric(config$max_candidate_pairs) ||
    is.na(config$max_candidate_pairs) ||
    config$max_candidate_pairs < 1
) {
  stop(
    "max_candidate_pairs must be a positive number.",
    call. = FALSE
  )
}

source(
  config$joining_script_path,
  local = TRUE
)


# ==================================================================
# 3. FILE READING AND REPORT HELPERS
# ==================================================================

read_evaluation_file <- function(path, sheet = NULL) {
  extension <- tolower(tools::file_ext(path))

  if (extension == "csv") {
    data <- readr::read_csv(
      file = path,
      col_types = readr::cols(
        .default = readr::col_character()
      ),
      na = character(),
      trim_ws = FALSE,
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = FALSE
    )

    if (nrow(readr::problems(data)) > 0L) {
      stop(
        "CSV structural parsing problems in: ",
        basename(path),
        call. = FALSE
      )
    }
  } else if (extension %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(path)

    if (is.null(sheet)) {
      if (length(sheets) != 1L) {
        stop(
          "Specify the worksheet in the configuration for: ",
          basename(path),
          "\nAvailable worksheets: ",
          paste(sheets, collapse = ", "),
          call. = FALSE
        )
      }

      sheet <- sheets[[1L]]
    }

    data <- readxl::read_excel(
      path = path,
      sheet = sheet,
      col_types = "text",
      trim_ws = FALSE,
      .name_repair = "minimal"
    )
  } else {
    stop(
      "Supported formats are CSV, XLSX, and XLS: ",
      basename(path),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L || ncol(data) == 0L) {
    stop(
      "The selected dataset is empty: ",
      basename(path),
      call. = FALSE
    )
  }

  if (
    anyNA(names(data)) ||
      any(trimws(names(data)) == "") ||
      anyDuplicated(names(data)) > 0L
  ) {
    stop(
      "Column headers must be nonblank and unique: ",
      basename(path),
      call. = FALSE
    )
  }

  tibble::as_tibble(
    data,
    .name_repair = "check_unique"
  )
}

# Prevent source values in reports from being interpreted as
# spreadsheet formulas when a CSV is opened in Excel.
protect_spreadsheet_text <- function(data) {
  data |>
    dplyr::mutate(
      dplyr::across(
        where(is.character),
        function(value) {
          risky <- !is.na(value) &
            stringr::str_detect(
              value,
              "^[[:space:]]*[=+@-]"
            )

          value[risky] <- paste0("'", value[risky])
          value
        }
      )
    )
}

write_evaluation_report <- function(data, filename, directory) {
  readr::write_csv(
    protect_spreadsheet_text(data),
    file.path(directory, filename),
    na = ""
  )
}


# ==================================================================
# 4. EXPLORATORY PROFILING HELPERS
# ==================================================================

profile_all_columns <- function(data, source) {
  purrr::map_dfr(
    names(data),
    function(field) {
      value <- ems_clean(data[[field]])
      present <- value[!is.na(value)]

      tibble::tibble(
        source = source,
        field = field,
        imported_class = paste(
          class(data[[field]]),
          collapse = "/"
        ),
        rows = nrow(data),
        nonmissing = length(present),
        distinct_nonmissing = dplyr::n_distinct(present),

        minimum_text_length = if (length(present) > 0L) {
          min(nchar(present))
        } else {
          NA_integer_
        },

        maximum_text_length = if (length(present) > 0L) {
          max(nchar(present))
        } else {
          NA_integer_
        },

        numeric_format_percent = if (length(present) > 0L) {
          100 *
            mean(
              stringr::str_detect(
                present,
                "^[+-]?[0-9]+(\\.[0-9]+)?$"
              )
            )
        } else {
          NA_real_
        },

        timestamp_like_percent = if (length(present) > 0L) {
          100 *
            mean(
              stringr::str_detect(
                present,
                "\\d{1,4}[-/]\\d{1,2}[-/]\\d{1,4}"
              )
            )
        } else {
          NA_real_
        }
      )
    }
  )
}

category_inventory <- function(data, fields, source) {
  purrr::map_dfr(
    intersect(fields, names(data)),
    function(field) {
      tibble::tibble(
        value = ems_clean(data[[field]])
      ) |>
        dplyr::count(
          .data$value,
          name = "records"
        ) |>
        dplyr::mutate(
          source = source,
          field = field,
          .before = 1
        )
    }
  )
}

identifier_profile <- function(data, fields) {
  purrr::map_dfr(
    fields,
    function(field) {
      value <- ems_clean(
        ems_column(data, field)
      )

      frequencies <- table(
        value,
        useNA = "no"
      )

      tibble::tibble(
        field = field,
        column_present = field %in% names(data),
        nonmissing = sum(!is.na(value)),
        distinct_nonmissing = length(frequencies),
        repeated_values = sum(frequencies > 1L),
        rows_in_repeated_values = sum(
          frequencies[frequencies > 1L]
        )
      )
    }
  )
}

datetime_profile <- function(data, field, timezone, source) {
  text <- ems_clean(
    ems_column(data, field)
  )

  parsed <- ems_parse_datetime(
    ems_column(data, field),
    timezone
  )

  available <- parsed[!is.na(parsed)]

  tibble::tibble(
    source = source,
    field = field,
    assumed_timezone = timezone,
    source_nonmissing = sum(!is.na(text)),
    parsed = length(available),
    invalid_nonmissing = sum(
      !is.na(text) & is.na(parsed)
    ),

    earliest_utc = if (length(available) > 0L) {
      format(
        min(available),
        "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
    } else {
      NA_character_
    },

    latest_utc = if (length(available) > 0L) {
      format(
        max(available),
        "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
    } else {
      NA_character_
    },

    midnight_percent = if (length(available) > 0L) {
      100 *
        mean(
          format(
            available,
            "%H:%M:%S",
            tz = timezone
          ) ==
            "00:00:00"
        )
    } else {
      NA_real_
    }
  )
}


# ==================================================================
# 5. MAIN EVALUATION FUNCTION
# ==================================================================

evaluate_ems_joins <- function(config) {
  run_id <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  output_path <- tempfile(
    pattern = paste0("ems_evaluation_", run_id, "_"),
    tmpdir = config$output_directory
  )

  dir.create(
    config$output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.create(output_path, recursive = TRUE)) {
    stop(
      "Could not create the evaluation output directory.",
      call. = FALSE
    )
  }

  write_report <- function(data, filename) {
    write_evaluation_report(
      data,
      filename,
      output_path
    )
  }

  message("Reading MSSS data...")

  msss <- read_evaluation_file(
    config$msss_path,
    config$msss_sheet
  )

  message("Reading EMS data...")

  ems <- read_evaluation_file(
    config$ems_path,
    config$ems_sheet
  )

  crosswalk <- if (is.null(config$facility_crosswalk_path)) {
    NULL
  } else {
    read_evaluation_file(
      config$facility_crosswalk_path,
      config$crosswalk_sheet
    )
  }

  message("Writing exploratory column summaries...")

  write_report(
    dplyr::bind_rows(
      profile_all_columns(msss, "MSSS"),
      profile_all_columns(ems, "EMS")
    ),
    "column_profiles.csv"
  )

  write_report(
    dplyr::bind_rows(
      category_inventory(
        msss,
        c(
          "Facility",
          "Provider",
          "Provider.ID",
          "Organization",
          "Gender",
          "Age.Units",
          "Disposition",
          "Current.Patient.Class",
          "year"
        ),
        "MSSS"
      ),

      category_inventory(
        ems,
        c(
          "Destination Facility Code",
          "Destination Facility Name",
          "Destination Facility",
          "Destination Facility Type",
          "Gender",
          "Hour of Day",
          "Transport Disposition",
          "Incident Patient Disposition",
          "Type of Service Requested",
          "Hospital Linkage Flag"
        ),
        "EMS"
      )
    ),
    "categorical_inventory_LOCAL_REVIEW.csv"
  )

  write_report(
    identifier_profile(
      ems,
      c(
        "External Report ID",
        "Incident Number",
        "EMS Response Number",
        "Data Provider UID",
        "Data Provider System Number"
      )
    ),
    "identifier_profiles.csv"
  )

  write_report(
    dplyr::bind_rows(
      datetime_profile(
        msss,
        "Admitted",
        "America/Detroit",
        "MSSS"
      ),
      datetime_profile(
        msss,
        "Discharged",
        "America/Detroit",
        "MSSS"
      ),
      datetime_profile(
        ems,
        "Event Date (UTC)",
        "UTC",
        "EMS"
      ),
      datetime_profile(
        ems,
        "Event Local Date",
        "UTC",
        "EMS"
      )
    ),
    "timestamp_profiles.csv"
  )

  message("Preparing linkage fields...")

  prepared <- prepare_ems_benchmark(
    msss,
    ems,
    crosswalk
  )

  age_comparable <- !is.na(prepared$ems$reported_age) &
    !is.na(prepared$ems$derived_age)

  write_report(
    tibble::tibble(
      ems_rows = nrow(ems),

      reported_age_available = sum(
        !is.na(prepared$ems$reported_age)
      ),

      derived_age_available = sum(
        !is.na(prepared$ems$derived_age)
      ),

      both_ages_available = sum(age_comparable),

      ages_differ_more_than_one_year = sum(
        age_comparable &
          abs(
            prepared$ems$reported_age -
              prepared$ems$derived_age
          ) >
            1,
        na.rm = TRUE
      )
    ),
    "age_quality.csv"
  )

  timestamp_difference <- as.numeric(
    difftime(
      prepared$ems$utc_event,
      prepared$ems$local_named_event,
      units = "mins"
    )
  )

  write_report(
    tibble::tibble(
      difference_minutes = timestamp_difference
    ) |>
      dplyr::count(
        .data$difference_minutes,
        name = "records"
      ),
    "ems_timestamp_field_agreement.csv"
  )

  registry <- ems_strategy_registry()

  write_report(
    registry,
    "strategy_registry.csv"
  )

  # Initialize metric columns so failed or inapplicable strategies
  # still produce a consistent summary-table structure.
  empty_metrics <- tibble::tibble(
    candidate_pairs = NA_integer_,
    ems_with_candidates = NA_integer_,
    ambiguous_ems = NA_integer_,
    unique_proposals = NA_integer_,
    distinct_msss_proposed = NA_integer_,
    reciprocal_one_to_one = NA_integer_,
    multiple_response_encounters = NA_integer_,
    proposals_with_contradictions = NA_integer_
  )

  summaries <- list()

  for (anchor in unique(registry$anchor)) {
    message("Building candidate evidence for: ", anchor)

    universe <- tryCatch(
      ems_candidate_universe(
        prepared,
        anchor,
        max_pairs = config$max_candidate_pairs
      ),
      error = function(error) error
    )

    anchor_strategies <- registry |>
      dplyr::filter(
        .data$anchor == anchor
      )

    if (
      !inherits(universe, "error") &&
        isTRUE(config$write_candidate_evidence)
    ) {
      write_report(
        universe,
        paste0(
          "candidate_evidence_",
          anchor,
          "_LOCAL_REVIEW.csv"
        )
      )
    }

    for (i in seq_len(nrow(anchor_strategies))) {
      strategy <- anchor_strategies[
        i,
        ,
        drop = FALSE
      ]

      if (inherits(universe, "error")) {
        result_row <- dplyr::bind_cols(
          strategy,
          empty_metrics
        ) |>
          dplyr::mutate(
            status = "error",
            error = conditionMessage(universe)
          )
      } else {
        available_time <- any(
          !is.na(prepared$ems[[anchor]])
        )

        available_facility <- if (strategy$facility_mode == "crosswalk") {
          any(
            !is.na(prepared$ems$facility_crosswalk)
          ) &&
            any(
              !is.na(prepared$msss$facility_crosswalk)
            )
        } else {
          any(
            !is.na(prepared$ems$facility_name)
          ) &&
            any(
              !is.na(prepared$msss$facility_name)
            )
        }

        available_age <- any(
          !is.na(prepared$ems$age)
        ) &&
          any(
            !is.na(prepared$msss$age)
          )

        available_zip <- any(
          !is.na(prepared$ems$home_zip)
        ) &&
          switch(
            strategy$zip_mode,

            assigned = any(
              !is.na(prepared$msss$assigned_zip)
            ),

            reported = any(
              !is.na(prepared$msss$reported_zip)
            ),

            either = any(
              !is.na(prepared$msss$assigned_zip) |
                !is.na(prepared$msss$reported_zip)
            )
          )

        applicable <- available_time &&
          (!strategy$require_facility || available_facility) &&
          (!strategy$require_age || available_age) &&
          (!strategy$require_zip || available_zip)

        if (!applicable) {
          result_row <- dplyr::bind_cols(
            strategy,
            empty_metrics
          ) |>
            dplyr::mutate(
              status = "not_applicable",
              error = paste(
                "One or more required evidence fields",
                "have no usable values."
              )
            )
        } else {
          evaluated <- tryCatch(
            run_ems_strategy(
              universe,
              strategy
            ),
            error = function(error) error
          )

          if (inherits(evaluated, "error")) {
            result_row <- dplyr::bind_cols(
              strategy,
              empty_metrics
            ) |>
              dplyr::mutate(
                status = "error",
                error = conditionMessage(evaluated)
              )
          } else {
            result_row <- dplyr::bind_cols(
              strategy,
              evaluated$metrics
            ) |>
              dplyr::mutate(
                status = "ok",
                error = NA_character_
              )
          }
        }
      }

      summaries[[length(summaries) + 1L]] <- result_row
    }

    # Save intermediate results after each timestamp anchor.
    write_report(
      dplyr::bind_rows(summaries),
      "strategy_summary.csv"
    )
  }

  summary <- dplyr::bind_rows(summaries) |>
    dplyr::mutate(
      ems_without_candidates = nrow(ems) - .data$ems_with_candidates,

      ems_without_unique_proposals = nrow(ems) - .data$unique_proposals
    )

  write_report(
    summary,
    "strategy_summary.csv"
  )

  selected <- select_automatic_ems_strategy(
    summary
  )

  selected_candidates <- NULL

  if (!is.null(selected)) {
    write_report(
      selected,
      "automatic_selection.csv"
    )

    if (
      selected$unique_proposals > 0L &&
        isTRUE(config$write_candidate_evidence)
    ) {
      selected_universe <- ems_candidate_universe(
        prepared,
        selected$anchor,
        max_pairs = config$max_candidate_pairs
      )

      selected_result <- run_ems_strategy(
        selected_universe,
        selected
      )

      selected_candidates <- selected_result$candidates

      write_report(
        selected_candidates,
        "selected_strategy_candidates_LOCAL_REVIEW.csv"
      )
    }
  }

  # Fingerprints identify the exact files used for this evaluation.
  # They are not patient identifiers.
  manifest <- tibble::tibble(
    source = c("MSSS", "EMS"),
    filename = c(
      basename(config$msss_path),
      basename(config$ems_path)
    ),
    rows = c(nrow(msss), nrow(ems)),
    columns = c(ncol(msss), ncol(ems)),
    file_md5 = unname(
      tools::md5sum(
        c(
          config$msss_path,
          config$ems_path
        )
      )
    )
  )

  write_report(
    manifest,
    "input_manifest.csv"
  )

  writeLines(
    c(
      paste(
        "Benchmark version:",
        EMS_BENCHMARK_VERSION
      ),
      paste("Executed:", Sys.time()),
      paste("Configured strategies:", nrow(registry)),
      paste(
        "Candidate limit per anchor:",
        config$max_candidate_pairs
      ),
      "",
      "MSSS unoffset timestamps interpreted as America/Detroit.",
      "Both EMS timestamp columns interpreted as UTC.",
      "Excel serial dates assume the 1900 date system.",
      "No durations were used to infer hospital arrival.",
      "Midnight values were not automatically classified as date-only.",
      "",
      "Metrics describe linkage yield and ambiguity, not accuracy.",
      "The automatic choice is a provisional completeness-based selection.",
      "Row numbers refer only to the exact input files in input_manifest.csv.",
      "No source records were merged, deleted, or overwritten.",
      "",
      "LOCAL_REVIEW outputs must remain in the approved environment.",
      "Review all reports for disclosure before sharing.",
      "Spreadsheet-formula-like text is prefixed with an apostrophe",
      "in CSV reports; original inputs are unchanged."
    ),
    file.path(
      output_path,
      "execution_notes.txt"
    )
  )

  writeLines(
    capture.output(sessionInfo()),
    file.path(
      output_path,
      "session_info.txt"
    )
  )

  message("Evaluation complete.")
  message("Reports saved to: ", output_path)

  list(
    output_directory = output_path,
    strategy_summary = summary,
    automatic_selection = selected,
    selected_candidates = selected_candidates,
    input_manifest = manifest
  )
}


# ==================================================================
# 6. RUN THE EVALUATION
# ==================================================================

evaluation_results <- evaluate_ems_joins(config)


# ==================================================================
# 7. DISPLAY RESULTS IN THE IDE
# ==================================================================

message("\nHighest-yield completed strategies:")

top_strategies <- evaluation_results$strategy_summary |>
  dplyr::filter(
    .data$status == "ok"
  ) |>
  dplyr::arrange(
    dplyr::desc(.data$unique_proposals),
    dplyr::desc(.data$distinct_msss_proposed),
    .data$proposals_with_contradictions
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "strategy_id",
      "unique_proposals",
      "distinct_msss_proposed",
      "ambiguous_ems",
      "proposals_with_contradictions"
    ))
  ) |>
  head(10L)

print(top_strategies)

message("\nSuggested automatic strategy:")
print(evaluation_results$automatic_selection)

# Optional: uncomment to inspect the complete summary in RStudio.
View(evaluation_results$strategy_summary)
