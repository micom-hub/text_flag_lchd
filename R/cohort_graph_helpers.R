# R/cohort_graph_helpers.R

cohort_member_upgrade <- function(member) {
  if (is.null(member$is_index)) {
    member$is_index <- FALSE
  }

  if (is.null(member$associations)) {
    member$associations <- list()

    # Recover the index relationship from older saved search snapshots.
    old_index <- member$search_snapshot$index_id

    if (
      is.character(old_index) &&
        length(old_index) == 1L &&
        !is.na(old_index) &&
        nzchar(old_index) &&
        !identical(member$reason, "Explicitly added index encounter")
    ) {
      key <- digest::digest(
        list(old_index, member$search_snapshot),
        algo = "sha256"
      )

      member$associations[[key]] <- list(
        index_record_id = old_index,
        match_reason = member$reason,
        search_snapshot = member$search_snapshot,
        added_at = member$added_at
      )
    }

    if (identical(member$reason, "Explicitly added index encounter")) {
      member$is_index <- TRUE
    }
  }

  if (is.null(member$notes)) {
    member$notes <- ""
  }
  member
}

cohort_upgrade <- function(cohort) {
  if (is.null(cohort)) {
    return(NULL)
  }

  if (is.null(cohort$members)) {
    cohort$members <- list()
  }

  cohort$members <- lapply(
    cohort$members,
    cohort_member_upgrade
  )

  cohort
}

cohort_edges <- function(cohort) {
  empty <- tibble::tibble(
    from = character(),
    to = character()
  )

  if (is.null(cohort) || !length(cohort$members)) {
    return(empty)
  }

  edges <- purrr::map_dfr(
    names(cohort$members),
    function(child) {
      associations <- cohort$members[[child]]$associations

      if (!length(associations)) {
        return(empty)
      }

      parents <- vapply(
        associations,
        function(x) x$index_record_id,
        character(1)
      )

      tibble::tibble(
        from = parents,
        to = child
      )
    }
  )

  edges |>
    dplyr::filter(
      .data$from %in% names(cohort$members),
      .data$to %in% names(cohort$members),
      .data$from != .data$to
    ) |>
    dplyr::distinct()
}

cohort_would_cycle <- function(cohort, parent, child) {
  if (identical(parent, child)) {
    return(TRUE)
  }

  edges <- cohort_edges(cohort)

  graph <- igraph::graph_from_data_frame(
    edges,
    directed = TRUE,
    vertices = data.frame(
      name = unique(c(names(cohort$members), parent, child))
    )
  )

  # Adding parent -> child creates a cycle if child already reaches parent.
  distance <- igraph::distances(
    graph,
    v = child,
    to = parent,
    mode = "out"
  )

  is.finite(distance[1, 1])
}

cohort_new_member <- function(record, reason = "") {
  list(
    is_index = FALSE,
    index_added_at = NULL,
    added_at = as.character(Sys.time()),
    reason = reason,
    notes = "",
    associations = list(),
    record_number_at_addition = record$record_number[[1L]],
    event_date = as.character(record$event_date[[1L]]),
    facility = workflow_value(record$facility),
    summary = list(
      age = workflow_value(record$age_years),
      sex = workflow_value(record$sex),
      facility = workflow_value(record$facility),
      complaint = workflow_value(record$complaint),
      encounter_reason = workflow_value(record$encounter_reason)
    )
  )
}

cohort_index_ids <- function(cohort) {
  if (is.null(cohort) || !length(cohort$members)) {
    return(character())
  }

  names(cohort$members)[
    vapply(
      cohort$members,
      function(x) isTRUE(x$is_index),
      logical(1)
    )
  ]
}

cohort_parent_ids <- function(member) {
  if (!length(member$associations)) {
    return(character())
  }

  unique(vapply(
    member$associations,
    function(x) x$index_record_id,
    character(1)
  ))
}

cohort_member_reasons <- function(member) {
  reasons <- if (length(member$associations)) {
    vapply(
      member$associations,
      function(x) x$match_reason,
      character(1)
    )
  } else {
    member$reason
  }

  paste(unique(reasons[nzchar(reasons)]), collapse = " | ")
}

cohort_graph_data <- function(cohort, records) {
  cohort <- cohort_upgrade(cohort)

  if (is.null(cohort) || !length(cohort$members)) {
    return(NULL)
  }

  ids <- names(cohort$members)
  position <- match(ids, records$record_id)

  nodes <- purrr::map_dfr(
    seq_along(ids),
    function(i) {
      member <- cohort$members[[ids[i]]]
      found <- !is.na(position[i])

      if (found) {
        record <- records[position[i], , drop = FALSE]

        number <- record$record_number[[1L]]
        date <- record$event_date[[1L]]

        summary <- list(
          age = workflow_value(record$age_years),
          sex = workflow_value(record$sex),
          facility = workflow_value(record$facility),
          complaint = workflow_value(record$complaint),
          encounter_reason = workflow_value(record$encounter_reason)
        )
      } else {
        number <- member$record_number_at_addition
        date <- suppressWarnings(as.Date(member$event_date))
        summary <- member$summary

        if (is.null(summary)) {
          summary <- list(
            age = "Not available",
            sex = "Not available",
            facility = member$facility,
            complaint = "Not available",
            encounter_reason = "Not available"
          )
        }
      }

      safe <- function(x) {
        workflow_escape(workflow_value(x))
      }

      shorten <- function(x, maximum = 180L) {
        value <- workflow_value(x)
        if (nchar(value) > maximum) {
          paste0(substr(value, 1L, maximum), "…")
        } else {
          value
        }
      }

      hover <- paste0(
        "<b>Record ",
        number,
        "</b>",
        if (isTRUE(member$is_index)) " — Index" else " — Similar encounter",
        "<br><b>Date:</b> ",
        safe(as.character(date)),
        "<br><b>Age:</b> ",
        safe(summary$age),
        "<br><b>Sex:</b> ",
        safe(summary$sex),
        "<br><b>Facility:</b> ",
        safe(summary$facility),
        "<br><b>Complaint:</b> ",
        safe(shorten(summary$complaint)),
        "<br><b>Encounter reason:</b> ",
        safe(shorten(summary$encounter_reason)),
        "<br>",
        if (found) "Click for full details" else "Not in the current import"
      )

      tibble::tibble(
        record_id = ids[i],
        record_number = number,
        date = date,
        is_index = isTRUE(member$is_index),
        available = found,
        hover = hover
      )
    }
  )

  edges <- cohort_edges(cohort)

  # Build a tree projection for vertical layout.
  # Actual multiple-parent edges are all retained in the final graph.
  primary_edges <- edges |>
    dplyr::group_by(.data$to) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()

  root_ids <- setdiff(ids, primary_edges$to)

  layout_edges <- dplyr::bind_rows(
    primary_edges,
    tibble::tibble(
      from = rep("__layout_root__", length(root_ids)),
      to = root_ids
    )
  )

  graph <- igraph::graph_from_data_frame(
    layout_edges,
    directed = TRUE,
    vertices = data.frame(
      name = c("__layout_root__", ids)
    )
  )

  if (!igraph::is_dag(graph)) {
    stop("The saved cohort contains circular associations.")
  }

  root_position <- match("__layout_root__", igraph::V(graph)$name)

  layout <- igraph::layout_as_tree(
    graph,
    root = root_position,
    mode = "out"
  )

  position <- match(ids, igraph::V(graph)$name)

  # Tree horizontal spacing becomes timeline vertical spacing.
  nodes$y <- layout[position, 1L]

  list(
    nodes = nodes,
    edges = edges
  )
}
