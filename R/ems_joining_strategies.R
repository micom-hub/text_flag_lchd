# R/ems_joining_strategies.R
#
# Exploratory EMS-to-MSSS linkage.
# Dependencies: dplyr, tibble, purrr, stringr, lubridate, tidyr
#
# All links are proposals. No records are merged or deleted here.

EMS_BENCHMARK_VERSION <- "ems-exploration-1.0.0"

# We propose the following joining strategy families:
#  facility_age_zip, using time + facility + age + zip code
# 

# ------------------------------------------------------------------
# Basic normalization
# ------------------------------------------------------------------

ems_text <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  }

  as.character(x)
}

ems_clean <- function(x) {
  x <- stringr::str_trim(ems_text(x))
  x[x == ""] <- NA_character_
  x
}

ems_column <- function(data, name) {
  if (!name %in% names(data)) {
    return(rep(NA_character_, nrow(data)))
  }

  data[[name]]
}

ems_number <- function(x) {
  x <- ems_clean(x)

  valid <- !is.na(x) &
    stringr::str_detect(x, "^[+-]?[0-9]+(\\.[0-9]+)?$")

  result <- rep(NA_real_, length(x))
  result[valid] <- suppressWarnings(as.numeric(x[valid]))
  result
}

ems_zip <- function(x) {
  x <- ems_clean(x)

  valid <- !is.na(x) &
    stringr::str_detect(x, "^\\d{5}(-\\d{4})?$")

  result <- rep(NA_character_, length(x))
  result[valid] <- substr(x[valid], 1L, 5L)
  result
}

ems_sex <- function(x) {
  x <- toupper(ems_clean(x))

  dplyr::case_when(
    x %in% c("F", "FEMALE") ~ "F",
    x %in% c("M", "MALE") ~ "M",
    TRUE ~ NA_character_
  )
}

ems_facility_name <- function(x) {
  ems_clean(x) |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", " ") |>
    stringr::str_squish()
}


# ------------------------------------------------------------------
# Timestamp parsing
# ------------------------------------------------------------------

ems_parse_datetime <- function(x, timezone) {
  # Preserve already-encoded instants.
  if (inherits(x, "POSIXt")) {
    return(lubridate::with_tz(x, timezone))
  }

  if (inherits(x, "Date")) {
    return(as.POSIXct(x, tz = timezone))
  }

  text <- ems_clean(x)

  output <- as.POSIXct(
    rep(NA_real_, length(text)),
    origin = "1970-01-01",
    tz = timezone
  )

  available <- which(!is.na(text))

  if (length(available) == 0L) {
    return(output)
  }

  # Explicitly offset-bearing ISO timestamps.
  offset <- stringr::str_detect(
    text[available],
    "(Z|[+-][0-9]{2}:?[0-9]{2})$"
  )

  offset_indices <- available[offset]

  if (length(offset_indices) > 0L) {
    output[offset_indices] <- suppressWarnings(
      lubridate::ymd_hms(
        text[offset_indices],
        tz = "UTC",
        quiet = TRUE
      )
    )
  }

  local_indices <- available[!offset]

  if (length(local_indices) > 0L) {
    output[local_indices] <- suppressWarnings(
      lubridate::parse_date_time(
        text[local_indices],
        orders = c(
          "%m/%d/%Y %H:%M:%S",
          "%m/%d/%Y %H:%M",
          "%m/%d/%Y",
          "%Y-%m-%d %H:%M:%S",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%d",
          "%Y-%m-%dT%H:%M:%S",
          "%m/%d/%Y %I:%M:%S %p",
          "%m/%d/%Y %I:%M %p"
        ),
        exact = TRUE,
        tz = timezone,
        quiet = TRUE
      )
    )
  }

  # Excel serial values: common 1900 date system.
  # Report this assumption in the accompanying execution notes.
  serial_indices <- which(
    !is.na(text) &
      is.na(output) &
      stringr::str_detect(text, "^\\d{5}(\\.\\d+)?$")
  )

  if (length(serial_indices) > 0L) {
    serial <- as.numeric(text[serial_indices])

    plausible <- serial >= 20000 & serial <= 80000
    serial_indices <- serial_indices[plausible]
    serial <- serial[plausible]

    if (length(serial_indices) > 0L) {
      day <- as.Date(floor(serial), origin = "1899-12-30")
      seconds <- round((serial - floor(serial)) * 86400)

      rollover <- seconds >= 86400
      day[rollover] <- day[rollover] + 1
      seconds[rollover] <- 0

      clock <- sprintf(
        "%s %02d:%02d:%02d",
        day,
        seconds %/% 3600,
        (seconds %% 3600) %/% 60,
        seconds %% 60
      )

      output[serial_indices] <- suppressWarnings(
        lubridate::parse_date_time(
          clock,
          orders = "%Y-%m-%d %H:%M:%S",
          exact = TRUE,
          tz = timezone,
          quiet = TRUE
        )
      )
    }
  }

  output
}

ems_birth_date <- function(x) {
  # DOB is a calendar date, not an event instant.
  if (inherits(x, "Date")) {
    return(x)
  }

  if (inherits(x, "POSIXt")) {
    return(as.Date(x, tz = lubridate::tz(x)))
  }

  as.Date(
    ems_parse_datetime(x, "UTC"),
    tz = "UTC"
  )
}

ems_completed_age <- function(birth_date, event_date) {
  valid <- !is.na(birth_date) &
    !is.na(event_date) &
    birth_date <= event_date

  output <- rep(NA_real_, length(birth_date))

  output[valid] <- as.integer(format(event_date[valid], "%Y")) -
    as.integer(format(birth_date[valid], "%Y")) -
    as.integer(
      format(event_date[valid], "%m-%d") < format(birth_date[valid], "%m-%d")
    )

  output[!is.na(output) & (output < 0 | output > 120)] <- NA_real_
  output
}


# ------------------------------------------------------------------
# Optional reviewed facility crosswalk
# ------------------------------------------------------------------
#
# Columns:
#   source: "MSSS" or "EMS"
#   field: exact source field name
#   value: source code/name
#   canonical_id: reviewed facility identifier
#
# This first version does not resolve historical effective dates.
# Do not supply aliases that refer to different facilities over time.

ems_crosswalk_key <- function(data, source, crosswalk) {
  output <- rep(NA_character_, nrow(data))

  if (is.null(crosswalk)) {
    return(output)
  }

  required <- c("source", "field", "value", "canonical_id")

  if (!all(required %in% names(crosswalk))) {
    stop("Facility crosswalk needs: ", paste(required, collapse = ", "))
  }

  entries <- crosswalk |>
    dplyr::filter(.data$source == source)

  for (field in unique(entries$field)) {
    subset <- entries[entries$field == field, , drop = FALSE]

    alias <- ems_clean(subset$value)
    canonical <- ems_clean(subset$canonical_id)

    if (
      anyNA(alias) ||
        anyNA(canonical) ||
        anyDuplicated(alias) > 0L
    ) {
      stop("Crosswalk aliases must be nonmissing and unique per field.")
    }

    values <- ems_clean(ems_column(data, field))
    matched <- canonical[match(values, alias)]

    conflict <- !is.na(output) &
      !is.na(matched) &
      output != matched

    if (any(conflict)) {
      stop("Conflicting facility crosswalk assignments within a record.")
    }

    use <- is.na(output) & !is.na(matched)
    output[use] <- matched[use]
  }

  output
}


# ------------------------------------------------------------------
# Source preparation
# ------------------------------------------------------------------

prepare_ems_benchmark <- function(
  msss,
  ems,
  crosswalk = NULL
) {
  if (!"Admitted" %in% names(msss)) {
    stop("MSSS must contain Admitted.")
  }

  if (!any(c("Event Date (UTC)", "Event Local Date") %in% names(ems))) {
    stop("EMS must contain Event Date (UTC) or Event Local Date.")
  }

  msss_age <- ems_number(ems_column(msss, "Calculated.Age"))
  msss_age[msss_age < 0 | msss_age > 120] <- NA_real_

  m <- tibble::tibble(
    msss_row = seq_len(nrow(msss)),
    admitted = ems_parse_datetime(
      ems_column(msss, "Admitted"),
      "America/Detroit"
    ),
    age = msss_age,
    assigned_zip = ems_zip(ems_column(msss, "Assigned.Zip")),
    reported_zip = ems_zip(ems_column(msss, "Reported.Zip")),
    sex = ems_sex(ems_column(msss, "Gender")),
    facility_name = ems_facility_name(ems_column(msss, "Provider")),
    facility_crosswalk = ems_crosswalk_key(msss, "MSSS", crosswalk)
  )

  utc <- ems_parse_datetime(
    ems_column(ems, "Event Date (UTC)"),
    "UTC"
  )

  # Meeting notes say Event Local Date is UTC.
  local_named <- ems_parse_datetime(
    ems_column(ems, "Event Local Date"),
    "UTC"
  )

  preferred <- utc
  preferred[is.na(preferred)] <- local_named[is.na(preferred)]

  birth <- ems_birth_date(
    ems_column(ems, "Patient Date Of Birth")
  )

  derived_age <- ems_completed_age(
    birth,
    as.Date(preferred, tz = "America/Detroit")
  )

  reported_age <- ems_number(
    ems_column(ems, "Age (years)")
  )

  reported_age[reported_age < 0 | reported_age > 120] <- NA_real_

  # Use reported age where available, otherwise DOB-derived age.
  age <- reported_age
  age[is.na(age)] <- derived_age[is.na(age)]

  facility <- ems_clean(
    ems_column(ems, "Destination Facility Name")
  )

  fallback <- ems_clean(
    ems_column(ems, "Destination Facility")
  )

  facility[is.na(facility)] <- fallback[is.na(facility)]

  e <- tibble::tibble(
    ems_row = seq_len(nrow(ems)),
    utc_event = utc,
    local_named_event = local_named,
    age = age,
    reported_age = reported_age,
    derived_age = derived_age,
    home_zip = ems_zip(ems_column(ems, "Patient Home ZIP Code")),
    sex = ems_sex(ems_column(ems, "Gender")),
    facility_name = ems_facility_name(facility),
    facility_crosswalk = ems_crosswalk_key(ems, "EMS", crosswalk)
  )

  list(msss = m, ems = e)
}


# ------------------------------------------------------------------
# Strategy registry
# ------------------------------------------------------------------

ems_strategy_registry <- function() {
  registry <- tidyr::crossing(
    anchor = c("utc_event", "local_named_event"),

    family = c(
      "facility_age_zip",
      "facility_age",
      "facility_zip",
      "age_zip"
    ),

    window = c("2h", "6h", "12h", "24h", "48h", "same_day"),

    age_tolerance = c(0, 1, 2),

    zip_mode = c("assigned", "reported", "either"),

    facility_mode = c("name", "crosswalk"),

    contradiction_policy = c("reject", "flag")
  ) |>
    dplyr::mutate(
      require_age = .data$family != "facility_zip",
      require_zip = .data$family != "facility_age",
      require_facility = .data$family != "age_zip"
    ) |>
    # Remove duplicate configurations for unused evidence.
    dplyr::filter(
      .data$require_age | .data$age_tolerance == 0,
      .data$require_zip | .data$zip_mode == "assigned",
      .data$require_facility | .data$facility_mode == "name"
    ) |>
    # Prefer stronger configurations when yields tie.
    dplyr::mutate(
      family_order = match(
        .data$family,
        c(
          "facility_age_zip",
          "facility_age",
          "facility_zip",
          "age_zip"
        )
      ),
      window_order = match(
        .data$window,
        c("2h", "6h", "12h", "24h", "same_day", "48h")
      )
    ) |>
    dplyr::arrange(
      .data$contradiction_policy != "reject",
      .data$family_order,
      .data$window_order,
      .data$age_tolerance,
      .data$facility_mode != "crosswalk"
    ) |>
    dplyr::mutate(
      strategy_id = paste(
        .data$anchor,
        .data$family,
        .data$window,
        paste0("age", .data$age_tolerance),
        .data$zip_mode,
        .data$facility_mode,
        .data$contradiction_policy,
        sep = "__"
      ),
      priority = dplyr::row_number()
    )

  registry
}


# ------------------------------------------------------------------
# Broad candidate universe, calculated once per time anchor
# ------------------------------------------------------------------

ems_candidate_universe <- function(
  prepared,
  anchor,
  max_pairs = 2000000L
) {
  m <- prepared$msss
  e <- prepared$ems

  timestamp <- e[[anchor]]

  if (all(is.na(timestamp))) {
    return(tibble::tibble())
  }

  result <- list()
  total <- 0L

  for (row in seq_len(nrow(e))) {
    if (is.na(timestamp[row])) {
      next
    }

    # Positive difference: admission occurs after EMS event.
    delta <- as.numeric(
      difftime(m$admitted, timestamp[row], units = "hours")
    )

    same_day <- as.Date(m$admitted, tz = "America/Detroit") ==
      as.Date(timestamp[row], tz = "America/Detroit")

    # Covers all configured windows and same-day comparisons.
    eligible <- (!is.na(delta) & delta >= 0 & delta <= 48) |
      (!is.na(same_day) & same_day)

    positions <- which(eligible)

    if (length(positions) == 0L) {
      next
    }

    total <- total + length(positions)

    if (total > max_pairs) {
      stop(
        "Candidate universe exceeds max_pairs. ",
        "No candidates were silently truncated. ",
        "Increase the limit in an approved environment or partition ",
        "by date with overlapping boundaries."
      )
    }

    result[[length(result) + 1L]] <- tibble::tibble(
      ems_row = row,
      msss_row = positions,
      delta_hours = delta[positions],
      same_day = same_day[positions]
    )
  }

  pairs <- dplyr::bind_rows(result)

  if (nrow(pairs) == 0L) {
    return(pairs)
  }

  mi <- pairs$msss_row
  ei <- pairs$ems_row

  agree <- function(a, b) {
    !is.na(a) & !is.na(b) & a == b
  }

  conflict <- function(a, b) {
    !is.na(a) & !is.na(b) & a != b
  }

  assigned_agree <- agree(m$assigned_zip[mi], e$home_zip[ei])
  reported_agree <- agree(m$reported_zip[mi], e$home_zip[ei])

  either_known <- !is.na(e$home_zip[ei]) &
    (!is.na(m$assigned_zip[mi]) | !is.na(m$reported_zip[mi]))

  pairs |>
    dplyr::mutate(
      age_difference = abs(m$age[mi] - e$age[ei]),

      assigned_zip_agree = assigned_agree,
      reported_zip_agree = reported_agree,
      either_zip_agree = assigned_agree | reported_agree,

      assigned_zip_conflict = conflict(
        m$assigned_zip[mi],
        e$home_zip[ei]
      ),
      reported_zip_conflict = conflict(
        m$reported_zip[mi],
        e$home_zip[ei]
      ),
      either_zip_conflict = either_known &
        !(assigned_agree | reported_agree),

      name_facility_agree = agree(
        m$facility_name[mi],
        e$facility_name[ei]
      ),
      crosswalk_facility_agree = agree(
        m$facility_crosswalk[mi],
        e$facility_crosswalk[ei]
      ),

      name_facility_conflict = conflict(
        m$facility_name[mi],
        e$facility_name[ei]
      ),
      crosswalk_facility_conflict = conflict(
        m$facility_crosswalk[mi],
        e$facility_crosswalk[ei]
      ),

      sex_conflict = conflict(m$sex[mi], e$sex[ei])
    )
}


# ------------------------------------------------------------------
# Run and evaluate a strategy
# ------------------------------------------------------------------

evaluate_ems_candidates <- function(candidates) {
  candidates <- candidates |>
    dplyr::add_count(.data$ems_row, name = "msss_candidates") |>
    dplyr::add_count(.data$msss_row, name = "ems_candidates") |>
    dplyr::mutate(
      unique_response_proposal = .data$msss_candidates == 1L,
      reciprocal_one_to_one = .data$msss_candidates == 1L &
        .data$ems_candidates == 1L
    )

  proposals <- candidates |>
    dplyr::filter(.data$unique_response_proposal)

  encounter_counts <- proposals |>
    dplyr::count(.data$msss_row, name = "responses")

  list(
    candidates = candidates,

    metrics = tibble::tibble(
      candidate_pairs = nrow(candidates),
      ems_with_candidates = dplyr::n_distinct(candidates$ems_row),

      ambiguous_ems = dplyr::n_distinct(
        candidates$ems_row[candidates$msss_candidates > 1L]
      ),

      unique_proposals = nrow(proposals),
      distinct_msss_proposed = dplyr::n_distinct(proposals$msss_row),
      reciprocal_one_to_one = sum(candidates$reciprocal_one_to_one),
      multiple_response_encounters = sum(encounter_counts$responses > 1L),
      proposals_with_contradictions = sum(proposals$any_conflict)
    )
  )
}

run_ems_strategy <- function(pairs, strategy) {
  if (nrow(pairs) == 0L) {
    # Supply the columns required by the shared evaluator.
    empty <- tibble::tibble(
      ems_row = integer(),
      msss_row = integer(),
      any_conflict = logical()
    )

    return(evaluate_ems_candidates(empty))
  }

  s <- as.list(strategy[1, , drop = FALSE])

  time_ok <- if (s$window == "same_day") {
    pairs$same_day
  } else {
    hours <- as.numeric(sub("h$", "", s$window))
    pairs$delta_hours >= 0 & pairs$delta_hours <= hours
  }

  age_ok <- !is.na(pairs$age_difference) &
    pairs$age_difference <= s$age_tolerance

  zip_ok <- pairs[[paste0(s$zip_mode, "_zip_agree")]]
  zip_conflict <- pairs[[paste0(s$zip_mode, "_zip_conflict")]]

  facility_ok <- pairs[[paste0(s$facility_mode, "_facility_agree")]]
  facility_conflict <- pairs[[paste0(s$facility_mode, "_facility_conflict")]]

  # Even when age is not required, known large differences are evidence.
  age_conflict <- !is.na(pairs$age_difference) &
    pairs$age_difference > s$age_tolerance

  any_conflict <- pairs$sex_conflict |
    zip_conflict |
    facility_conflict |
    age_conflict

  eligible <- time_ok

  if (s$require_age) {
    eligible <- eligible & age_ok
  }

  if (s$require_zip) {
    eligible <- eligible & zip_ok
  }

  if (s$require_facility) {
    eligible <- eligible & facility_ok
  }

  if (s$contradiction_policy == "reject") {
    eligible <- eligible & !any_conflict
  }

  candidates <- pairs |>
    dplyr::mutate(any_conflict = any_conflict) |>
    dplyr::filter(eligible %in% TRUE)

  evaluate_ems_candidates(candidates)
}

select_automatic_ems_strategy <- function(summary) {
  eligible <- summary |>
    dplyr::filter(.data$status == "ok") |>
    dplyr::arrange(
      dplyr::desc(.data$unique_proposals),
      dplyr::desc(.data$distinct_msss_proposed),
      .data$proposals_with_contradictions,
      .data$priority
    )

  if (nrow(eligible) == 0L) {
    return(NULL)
  }

  eligible[1, , drop = FALSE]
}
