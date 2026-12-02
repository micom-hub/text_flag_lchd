# Helpers that monitor the research workflow

# R/workflow_helpers.R

workflow_colors <- function(path = "aesthetics.yaml") {
  colors <- yaml::read_yaml(path)
  required <- c("primary", "secondary", "tertiary")

  valid <- vapply(
    required,
    function(name) {
      value <- colors[[name]]
      is.character(value) &&
        length(value) == 1L &&
        grepl("^#[0-9A-Fa-f]{6}$", value)
    },
    logical(1)
  )

  if (!all(valid)) {
    stop("aesthetics.yaml requires primary, secondary, tertiary hex colors.")
  }

  colors[required]
}

workflow_empty_state <- function() {
  list(
    version = 1L,
    cohorts = list(),
    reviews = list(),
    dismissals = list()
  )
}

workflow_read_state <- function(path) {
  if (!file.exists(path)) {
    return(workflow_empty_state())
  }

  state <- tryCatch(
    readRDS(path),
    error = function(e) {
      stop(
        "Cannot read local workflow state. Back up and inspect: ",
        path,
        ". The file has not been overwritten."
      )
    }
  )

  if (
    !is.list(state) ||
      !all(c("cohorts", "reviews", "dismissals") %in% names(state))
  ) {
    stop("Unrecognized local workflow-state format.")
  }

  state
}

workflow_write_rds <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)

  saveRDS(object, temporary)

  # Keep the last successful state as a recovery copy.
  if (file.exists(path)) {
    if (!file.copy(path, paste0(path, ".bak"), overwrite = TRUE)) {
      stop("Could not create workflow backup; changes were not committed.")
    }
  }

  if (!file.rename(temporary, path)) {
    stop("Could not replace workflow state. Check directory permissions.")
  }
}

workflow_read_views <- function(path) {
  if (!file.exists(path)) {
    return(list())
  }

  tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) {
      stop("Cannot read saved views; inspect ", path, " before continuing.")
    }
  )
}

workflow_write_views <- function(views, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)

  jsonlite::write_json(
    views,
    temporary,
    pretty = TRUE,
    auto_unbox = TRUE,
    null = "null"
  )

  if (file.exists(path)) {
    if (!file.copy(path, paste0(path, ".bak"), overwrite = TRUE)) {
      stop("Could not back up saved views.")
    }
  }

  if (!file.rename(temporary, path)) {
    stop("Could not save views.")
  }
}

workflow_records <- function(dataset) {
  records <- dataset$standard

  order_index <- order(
    records$event_datetime,
    seq_len(nrow(records)),
    na.last = TRUE
  )

  records$record_number <- match(seq_len(nrow(records)), order_index)
  records
}

workflow_value <- function(x) {
  if (length(x) == 0L || is.na(x[[1L]])) {
    return("Not available")
  }
  value <- as.character(x[[1L]])
  if (!nzchar(trimws(value))) "Not available" else value
}

workflow_terms <- function(query) {
  if (is.null(query) || !nzchar(trimws(query))) {
    return(character())
  }

  unique(trimws(strsplit(query, ";", fixed = TRUE)[[1L]])) |>
    (\(x) x[nzchar(x)])()
}

workflow_hits <- function(text, terms) {
  text <- as.character(text)
  text[is.na(text)] <- ""

  if (!length(terms)) {
    return(rep(FALSE, length(text)))
  }

  Reduce(
    `|`,
    lapply(
      terms,
      function(term) {
        stringr::str_detect(
          text,
          stringr::fixed(term, ignore_case = TRUE)
        )
      }
    )
  )
}

workflow_escape <- function(x) {
  as.character(htmltools::htmlEscape(x))
}

workflow_highlight <- function(text, terms) {
  if (is.na(text) || !nzchar(text)) {
    return("Not available")
  }
  if (!length(terms)) {
    return(workflow_escape(text))
  }

  locations <- do.call(
    rbind,
    lapply(
      terms,
      function(term) {
        stringr::str_locate_all(
          text,
          stringr::fixed(term, ignore_case = TRUE)
        )[[1L]]
      }
    )
  )

  if (is.null(locations) || !nrow(locations)) {
    return(workflow_escape(text))
  }

  locations <- locations[order(locations[, 1], locations[, 2]), , drop = FALSE]

  # Merge overlapping hits before inserting HTML.
  merged <- list()
  for (i in seq_len(nrow(locations))) {
    current <- locations[i, ]
    if (!length(merged)) {
      merged[[1L]] <- current
    } else {
      last <- length(merged)
      if (current[1] <= merged[[last]][2] + 1L) {
        merged[[last]][2] <- max(merged[[last]][2], current[2])
      } else {
        merged[[last + 1L]] <- current
      }
    }
  }

  output <- character()
  cursor <- 1L

  for (location in merged) {
    if (location[1] > cursor) {
      output <- c(
        output,
        workflow_escape(substr(text, cursor, location[1] - 1L))
      )
    }

    output <- c(
      output,
      paste0(
        "<mark>",
        workflow_escape(substr(text, location[1], location[2])),
        "</mark>"
      )
    )

    cursor <- location[2] + 1L
  }

  if (cursor <= nchar(text)) {
    output <- c(output, workflow_escape(substr(text, cursor, nchar(text))))
  }

  paste0(output, collapse = "")
}

workflow_context <- function(text, terms, radius = 10L, maximum = 3L) {
  if (is.na(text) || !nzchar(text) || !length(terms)) {
    return("")
  }

  hits <- do.call(
    rbind,
    lapply(
      terms,
      function(term) {
        stringr::str_locate_all(
          text,
          stringr::fixed(term, ignore_case = TRUE)
        )[[1L]]
      }
    )
  )

  if (is.null(hits) || !nrow(hits)) {
    return("")
  }

  words <- stringr::str_locate_all(text, "\\S+")[[1L]]
  hits <- hits[order(hits[, 1]), , drop = FALSE]

  snippets <- character()

  for (i in seq_len(min(nrow(hits), maximum))) {
    touched <- which(
      words[, 2] >= hits[i, 1] &
        words[, 1] <= hits[i, 2]
    )

    if (!length(touched)) {
      next
    }

    first <- max(1L, min(touched) - radius)
    last <- min(nrow(words), max(touched) + radius)

    snippet <- substr(text, words[first, 1], words[last, 2])
    snippet <- workflow_highlight(snippet, terms)

    snippets <- c(
      snippets,
      paste0(
        if (first > 1L) "… " else "",
        snippet,
        if (last < nrow(words)) " …" else ""
      )
    )
  }

  paste(unique(snippets), collapse = "<br><br>")
}

workflow_search_fields <- c(
  "complaint",
  "initial_complaint",
  "narrative",
  "diagnosis",
  "encounter_reason"
)

workflow_record_context <- function(record, terms) {
  pieces <- character()

  for (field in intersect(workflow_search_fields, names(record))) {
    snippet <- workflow_context(record[[field]][[1L]], terms)
    if (nzchar(snippet)) {
      pieces <- c(
        pieces,
        paste0("<strong>", workflow_escape(field), ":</strong> ", snippet)
      )
    }
  }

  paste(pieces, collapse = "<br><br>")
}

workflow_icd_codes <- function(text) {
  if (is.na(text) || !nzchar(text)) {
    return(character())
  }

  # MSSS diagnoses commonly have code^description^system records.
  entries <- unlist(strsplit(text, "[\r\n~]+"))
  codes <- trimws(sub("\\^.*$", "", entries))
  codes <- toupper(gsub("\\.", "", codes))

  unique(codes[grepl("^[A-Z][0-9][A-Z0-9]{1,5}$", codes)])
}

workflow_relevance <- function(records) {
  # Demonstration configuration; obtain LCHD approval before routine use.
  terms <- c("suicid", "self harm", "self-harm")
  codes <- c("R45851", "T1491XA")

  reasons <- vapply(
    seq_len(nrow(records)),
    function(i) {
      reason <- character()

      for (field in intersect(workflow_search_fields, names(records))) {
        value <- records[[field]][[i]]

        # Evaluate each term individually to retain explanations.
        matched <- terms[vapply(
          terms,
          function(term) workflow_hits(value, term)[[1L]],
          logical(1)
        )]

        if (length(matched)) {
          reason <- c(
            reason,
            paste0(field, ": ", paste(matched, collapse = ", "))
          )
        }
      }

      available_codes <- unique(c(
        workflow_icd_codes(records$diagnosis[[i]]),
        workflow_icd_codes(records$encounter_reason[[i]])
      ))

      code_hits <- intersect(available_codes, codes)

      if (length(code_hits)) {
        reason <- c(reason, paste0("code: ", paste(code_hits, collapse = ", ")))
      }

      paste(reason, collapse = "; ")
    },
    character(1)
  )

  records$rule_flag <- nzchar(reasons)
  records$flag_reason <- reasons
  records
}

workflow_review_table <- function(records, state) {
  records$review_status <- vapply(
    records$record_id,
    function(id) {
      review <- state$reviews[[id]]
      if (is.null(review$status)) "not_reviewed" else review$status
    },
    character(1)
  )

  records$excluded <- vapply(
    records$record_id,
    function(id) isTRUE(state$reviews[[id]]$excluded),
    logical(1)
  )

  records
}

workflow_similarity <- function(records, index_id, settings) {
  index_position <- match(index_id, records$record_id)
  if (is.na(index_position)) {
    return(tibble::tibble())
  }

  index <- records[index_position, , drop = FALSE]
  candidates <- records[records$record_id != index_id, , drop = FALSE]

  criteria <- settings$criteria
  if (!length(criteria) || !nrow(candidates)) {
    return(tibble::tibble())
  }

  age_delta <- abs(candidates$age_years - index$age_years[[1L]])

  date_delta <- as.numeric(
    candidates$event_date - index$event_date[[1L]]
  )

  same <- function(values, index_value) {
    !is.na(values) & !is.na(index_value) & values == index_value
  }

  date_match <- !is.na(date_delta) &
    abs(date_delta) <= settings$days

  if (settings$direction == "before") {
    date_match <- date_match & date_delta <= 0
  }
  if (settings$direction == "after") {
    date_match <- date_match & date_delta >= 0
  }

  index_codes <- unique(c(
    workflow_icd_codes(index$diagnosis[[1L]]),
    workflow_icd_codes(index$encounter_reason[[1L]])
  ))

  icd_match <- vapply(
    seq_len(nrow(candidates)),
    function(i) {
      codes <- unique(c(
        workflow_icd_codes(candidates$diagnosis[[i]]),
        workflow_icd_codes(candidates$encounter_reason[[i]])
      ))
      length(intersect(codes, index_codes)) > 0L
    },
    logical(1)
  )

  terms <- workflow_terms(settings$text)

  text_match <- rep(FALSE, nrow(candidates))
  for (field in intersect(workflow_search_fields, names(candidates))) {
    text_match <- text_match | workflow_hits(candidates[[field]], terms)
  }

  matches <- list(
    age = !is.na(age_delta) & age_delta <= settings$age,
    date = date_match,
    facility = same(candidates$facility, index$facility[[1L]]),
    zip = same(candidates$home_zip, index$home_zip[[1L]]),
    icd = icd_match,
    text = text_match
  )

  matrix <- do.call(cbind, matches[criteria])
  matrix[is.na(matrix)] <- FALSE

  count <- rowSums(matrix)
  eligible <- if (settings$logic == "all") {
    count == length(criteria)
  } else {
    count > 0L
  }

  candidates$criteria_matched <- count
  candidates$age_difference <- age_delta
  candidates$day_difference <- date_delta

  candidates$match_reason <- vapply(
    seq_len(nrow(candidates)),
    function(i) {
      labels <- criteria[as.logical(matrix[i, ])]
      paste(labels, collapse = "; ")
    },
    character(1)
  )

  candidates <- candidates[eligible, , drop = FALSE]

  candidates |>
    dplyr::arrange(
      dplyr::desc(.data$criteria_matched),
      abs(.data$day_difference),
      .data$record_number
    )
}

workflow_csv_safe <- function(data) {
  data |>
    dplyr::mutate(
      dplyr::across(
        where(is.character),
        function(x) {
          risky <- !is.na(x) & grepl("^[[:space:]]*[=+@-]", x)
          x[risky] <- paste0("'", x[risky])
          x
        }
      )
    )
}
