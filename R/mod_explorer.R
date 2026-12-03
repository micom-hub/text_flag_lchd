# R/mod_explorer.R

explorer_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::tags$p(
      class = "small text-muted",
      "Current explorer state is saved to your app folder"
    ),

    bslib::navset_tab(
      id = ns("workspace"),

      bslib::nav_panel(
        "Record explorer",
        value = "explorer",

        bslib::card(
          bslib::card_header("MSSS Record Explorer"),

          shiny::textOutput(ns("counts")),

          bslib::layout_columns(
            col_widths = c(3, 9),

            shiny::tags$div(
              class = "explorer-filters",

              shiny::selectInput(ns("view"), "Saved view", choices = NULL),
              shiny::actionButton(ns("load_view"), "Load"),
              shiny::actionButton(ns("save_view"), "Save current view"),
              shiny::actionButton(ns("delete_view"), "Delete saved view"),

              shiny::tags$hr(),

              shiny::uiOutput(ns("filters")),

              shiny::textInput(
                ns("query"),
                "Search clinical fields",
                placeholder = "die; hopeless"
              ),

              shiny::tags$p(
                class = "small text-muted",
                "Literal, case-insensitive substring search. ",
                "Separate alternatives with semicolons. ",
                "No stemming, semantic interpretation, or automatic negation."
              ),

              shiny::selectInput(
                ns("flag_filter"),
                "Rule flags",
                choices = c(
                  "All records" = "all",
                  "Flagged" = "flagged",
                  "Not flagged" = "unflagged"
                )
              ),

              shiny::selectInput(
                ns("status"),
                "Review queue",
                choices = c(
                  "All" = "all",
                  "Not reviewed" = "not_reviewed",
                  "Reviewed relevant" = "relevant",
                  "Reviewed not relevant" = "not_relevant",
                  "Needs follow-up" = "follow_up"
                )
              ),

              shiny::selectInput(
                ns("exclusion"),
                "Exclusions",
                choices = c(
                  "Active records" = "active",
                  "Excluded records" = "excluded",
                  "All records" = "all"
                )
              ),

              shiny::checkboxInput(
                ns("recent_first"),
                "Show recent encounters first",
                TRUE
              ),

              shiny::actionButton(ns("reset"), "Reset filters"),
              shiny::actionButton(ns("undo"), "Undo last workflow action")
            ),

            shiny::tags$div(
              shiny::textOutput(ns("filter_summary")),

              shiny::tags$details(
                shiny::tags$summary("Visible columns"),
                shiny::selectizeInput(
                  ns("columns"),
                  "Fields",
                  choices = NULL,
                  multiple = TRUE
                )
              ),

              DT::DTOutput(ns("table")),

              shiny::tags$p(
                class = "small text-muted",
                "Rule flags are provisional demonstration rules. ",
                "They are separate from reviewer judgments and are not risk scores."
              ),

              shiny::tags$details(
                shiny::tags$summary("Import validation"),
                DT::DTOutput(ns("issues"))
              )
            )
          )
        )
      ),

      bslib::nav_panel(
        "Investigation workspace",
        value = "investigation",
        cohort_builder_ui(ns("cohorts"))
      )
    )
  )
}

explorer_server <- function(
  id,
  dataset,
  state_path = "local_data/workflow_state.rds",
  views_path = "local_data/saved_views.json"
) {
  shiny::moduleServer(id, function(input, output, session) {
    state <- shiny::reactiveVal(workflow_read_state(state_path))
    views <- shiny::reactiveVal(workflow_read_views(views_path))
    undo_state <- shiny::reactiveVal(NULL)
    index_id <- shiny::reactiveVal(NULL)
    detail_id <- shiny::reactiveVal(NULL)

    commit <- function(next_state, remember = TRUE) {
      previous <- state()

      # Disk write succeeds before the in-memory state changes.
      workflow_write_rds(next_state, state_path)

      if (remember) {
        undo_state(previous)
      }
      state(next_state)
    }

    base_records <- shiny::reactive({
      shiny::req(dataset())
      workflow_relevance(workflow_records(dataset()))
    })

    records <- shiny::reactive({
      workflow_review_table(base_records(), state())
    })

    shiny::observeEvent(
      dataset(),
      {
        index_id(NULL)
        detail_id(NULL)

        if (is.null(dataset())) {
          return()
        }

        fields <- c(
          "event_date",
          "age_years",
          "facility",
          "complaint",
          "home_zip",
          "sex",
          "flag_reason",
          "review_status"
        )

        shiny::updateSelectizeInput(
          session,
          "columns",
          choices = as.list(fields),
          selected = c("event_date", "age_years", "facility", "complaint")
        )
      },
      ignoreNULL = FALSE
    )

    output$filters <- shiny::renderUI({
      shiny::req(dataset())
      data <- base_records()

      dates <- data$event_date[!is.na(data$event_date)]
      bounds <- if (length(dates)) range(dates) else NULL

      shiny::tagList(
        if (!is.null(bounds)) {
          shiny::dateRangeInput(
            session$ns("dates"),
            "Encounter dates",
            start = bounds[1],
            end = bounds[2]
          )
        },

        shiny::checkboxInput(
          session$ns("missing_dates"),
          "Include missing dates",
          TRUE
        ),

        shiny::checkboxInput(
          session$ns("age_enabled"),
          "Apply age filter",
          FALSE
        ),
        shiny::numericInput(session$ns("age_min"), "Minimum age", 0, min = 0),
        shiny::numericInput(session$ns("age_max"), "Maximum age", 24, min = 0),
        shiny::checkboxInput(
          session$ns("missing_age"),
          "Include missing ages",
          TRUE
        ),

        shiny::selectizeInput(
          session$ns("facilities"),
          "Facilities",
          choices = sort(unique(stats::na.omit(data$facility))),
          multiple = TRUE
        ),

        shiny::selectizeInput(
          session$ns("zips"),
          "Assigned/home ZIP",
          choices = sort(unique(stats::na.omit(data$home_zip))),
          multiple = TRUE
        )
      )
    })

    filtered <- shiny::reactive({
      data <- records()

      if (length(input$dates) == 2L && !anyNA(input$dates)) {
        keep <- !is.na(data$event_date) &
          data$event_date >= input$dates[1] &
          data$event_date <= input$dates[2]

        if (isTRUE(input$missing_dates)) {
          keep <- keep | is.na(data$event_date)
        }
        data <- data[keep %in% TRUE, , drop = FALSE]
      }

      if (isTRUE(input$age_enabled)) {
        shiny::req(
          is.finite(input$age_min),
          is.finite(input$age_max),
          input$age_min <= input$age_max
        )

        keep <- !is.na(data$age_years) &
          data$age_years >= input$age_min &
          data$age_years <= input$age_max

        if (isTRUE(input$missing_age)) {
          keep <- keep | is.na(data$age_years)
        }
        data <- data[keep %in% TRUE, , drop = FALSE]
      }

      if (length(input$facilities)) {
        data <- data[data$facility %in% input$facilities, , drop = FALSE]
      }

      if (length(input$zips)) {
        data <- data[data$home_zip %in% input$zips, , drop = FALSE]
      }

      if (identical(input$flag_filter, "flagged")) {
        data <- data[data$rule_flag, , drop = FALSE]
      }
      if (identical(input$flag_filter, "unflagged")) {
        data <- data[!data$rule_flag, , drop = FALSE]
      }

      if (!is.null(input$status) && input$status != "all") {
        data <- data[data$review_status == input$status, , drop = FALSE]
      }

      if (identical(input$exclusion, "active")) {
        data <- data[!data$excluded, , drop = FALSE]
      }
      if (identical(input$exclusion, "excluded")) {
        data <- data[data$excluded, , drop = FALSE]
      }

      terms <- workflow_terms(input$query)
      if (length(terms)) {
        keep <- rep(FALSE, nrow(data))
        for (field in intersect(workflow_search_fields, names(data))) {
          keep <- keep | workflow_hits(data[[field]], terms)
        }
        data <- data[keep, , drop = FALSE]
      }

      if (isTRUE(input$recent_first)) {
        data <- data[order(-data$record_number), , drop = FALSE]
        # Missing dates belong after dated encounters.
        data <- data[order(is.na(data$event_date)), , drop = FALSE]
      } else {
        data <- data[order(data$record_number), , drop = FALSE]
      }

      data
    })

    output$counts <- shiny::renderText({
      data <- records()
      paste(
        nrow(filtered()),
        "displayed /",
        nrow(data),
        "loaded;",
        sum(data$review_status == "not_reviewed"),
        "not reviewed;",
        sum(data$excluded),
        "excluded;",
        sum(data$rule_flag),
        "rule flagged"
      )
    })

    output$filter_summary <- shiny::renderText({
      pieces <- c(
        paste("Queue:", input$status),
        paste("Flags:", input$flag_filter),
        paste("Exclusions:", input$exclusion)
      )
      if (nzchar(input$query %||% "")) {
        pieces <- c(pieces, paste("Search:", input$query))
      }
      if (length(input$facilities)) {
        pieces <- c(
          pieces,
          paste("Facilities:", paste(input$facilities, collapse = ", "))
        )
      }
      if (length(input$zips)) {
        pieces <- c(pieces, paste("ZIP:", paste(input$zips, collapse = ", ")))
      }
      paste(pieces, collapse = " · ")
    })

    action_html <- function(label, class, id) {
      paste0(
        '<button type="button" class="btn btn-sm ',
        class,
        '" data-id="',
        as.character(htmltools::htmlEscape(id, attribute = TRUE)),
        '">',
        label,
        "</button>"
      )
    }

    output$table <- DT::renderDT(
      {
        data <- filtered()

        fields <- intersect(input$columns, names(data))
        display <- data |>
          dplyr::select(dplyr::all_of(c("record_number", fields)))

        display$Details <- vapply(
          data$record_id,
          function(id) {
            action_html("Details", "record-detail-button explorer-details", id)
          },
          character(1)
        )

        display$Index <- vapply(
          data$record_id,
          function(id) {
            action_html("Index", "btn-outline-primary explorer-index", id)
          },
          character(1)
        )

        display$Exclude <- vapply(
          seq_len(nrow(data)),
          function(i) {
            action_html(
              if (data$excluded[i]) "Restore" else "−",
              "btn-outline-danger explorer-exclude",
              data$record_id[i]
            )
          },
          character(1)
        )

        terms <- workflow_terms(input$query)

        if (length(terms)) {
          display$Context <- vapply(
            seq_len(nrow(data)),
            function(i) workflow_record_context(data[i, , drop = FALSE], terms),
            character(1)
          )
        }

        names(display)[1] <- "Record Number"

        html_columns <- which(
          names(display) %in% c("Details", "Index", "Exclude", "Context")
        )

        map <- c(
          "explorer-details" = "details",
          "explorer-index" = "index",
          "explorer-exclude" = "exclude"
        )

        callback <- DT::JS(paste(
          vapply(
            names(map),
            function(class) {
              target <- jsonlite::toJSON(
                session$ns(map[[class]]),
                auto_unbox = TRUE
              )
              sprintf(
                "table.on('click','button.%s',function(){
                Shiny.setInputValue(%s,$(this).attr('data-id'),{priority:'event'});
              });",
                class,
                target
              )
            },
            character(1)
          ),
          collapse = "\n"
        ))

        DT::datatable(
          display,
          rownames = FALSE,
          escape = setdiff(seq_len(ncol(display)), html_columns),
          selection = "none",
          callback = callback,
          options = list(
            pageLength = 15,
            scrollX = TRUE,
            ordering = FALSE,
            searching = FALSE,
            columnDefs = list(
              list(
                targets = which(
                  names(display) %in% c("Details", "Index", "Exclude")
                ) -
                  1L,
                className = "workflow-action-cell",
                orderable = FALSE
              ),

              list(
                targets = which(names(display) == "Context") - 1L,
                className = "workflow-context-cell"
              )
            )
          )
        )
      },
      server = TRUE
    )

    valid_id <- function(id) {
      is.character(id) &&
        length(id) == 1L &&
        !is.na(id) &&
        id %in% records()$record_id
    }

    open_details <- function(id) {
      shiny::req(valid_id(id))
      detail_id(id)

      data <- records()
      position <- match(id, data$record_id)
      record <- data[position, , drop = FALSE]
      review <- state()$reviews[[id]]

      sex_value <- toupper(trimws(
        as.character(record$sex[[1L]])
      ))

      sex_label <- dplyr::case_when(
        sex_value %in% c("M", "MALE") ~ "M",
        sex_value %in% c("F", "FEMALE") ~ "F",
        TRUE ~ "Not available / other"
      )

      icd_codes <- unique(c(
        workflow_icd_codes(record$diagnosis[[1L]]),
        workflow_icd_codes(record$encounter_reason[[1L]])
      ))

      code_label <- if (length(icd_codes)) {
        paste(icd_codes, collapse = ", ")
      } else {
        "Not available"
      }

      encounter_label <- if (is.na(record$event_datetime[[1L]])) {
        "Not available"
      } else {
        pretty_datetime(
          record$event_datetime,
          timezone = dataset()$metadata$timezone
        )[[1L]]
      }

      overview_field <- function(label, value, full_width = FALSE) {
        shiny::tags$div(
          class = if (full_width) {
            "record-overview-field record-overview-wide"
          } else {
            "record-overview-field"
          },

          shiny::tags$div(
            class = "record-overview-label",
            label
          ),

          shiny::tags$div(
            class = "record-overview-value",
            value
          )
        )
      }

      terms <- unique(c(
        workflow_terms(input$query),
        if (record$rule_flag) {
          c("suicid", "self harm", "self-harm")
        } else {
          character()
        }
      ))

      clinical <- lapply(
        c(
          complaint = "Current complaint",
          narrative = "Clinical narrative",
          diagnosis = "Diagnosis",
          encounter_reason = "Encounter reason"
        ) |>
          names(),
        function(field) {
          labels <- c(
            complaint = "Current complaint",
            narrative = "Clinical narrative",
            diagnosis = "Diagnosis",
            encounter_reason = "Encounter reason"
          )

          shiny::tagList(
            shiny::tags$h5(labels[[field]]),
            shiny::tags$div(
              class = "record-detail-text",
              htmltools::HTML(workflow_highlight(record[[field]][[1L]], terms))
            )
          )
        }
      )

      shiny::showModal(shiny::modalDialog(
        title = paste("Record", record$record_number),
        size = "l",
        easyClose = TRUE,

        shiny::tags$section(
          class = "record-overview",
          `aria-label` = "Record overview",

          shiny::tags$h5(
            class = "record-overview-title",
            "Overview"
          ),

          shiny::tags$div(
            class = "record-overview-grid",

            overview_field(
              "Encounter",
              encounter_label
            ),

            overview_field(
              "Age",
              workflow_value(record$age_years)
            ),

            overview_field(
              "Sex (M/F)",
              sex_label
            ),

            overview_field(
              "Facility",
              workflow_value(record$facility)
            ),

            overview_field(
              "Encounter Reason",
              workflow_value(record$encounter_reason),
              full_width = TRUE
            ),

            overview_field(
              "ICD-10 Codes",
              code_label,
              full_width = TRUE
            )
          )
        ),

        clinical,

        shiny::tags$p(
          class = "small text-muted",
          "Highlighted terms can occur in negated or historical statements. ",
          "Review context; the application does not determine intent."
        ),

        shiny::selectInput(
          session$ns("review_status"),
          "Reviewer judgment",
          choices = c(
            "Not reviewed" = "not_reviewed",
            "Reviewed relevant" = "relevant",
            "Reviewed not relevant" = "not_relevant",
            "Needs follow-up" = "follow_up"
          ),
          selected = record$review_status
        ),

        shiny::textAreaInput(
          session$ns("review_notes"),
          "Review notes",
          value = review$notes %||% "",
          rows = 3
        ),

        shiny::tags$details(
          shiny::tags$summary("Complete source record"),
          DT::DTOutput(session$ns("source_detail"))
        ),

        footer = shiny::tagList(
          shiny::actionButton(session$ns("save_review"), "Save review"),
          shiny::actionButton(session$ns("detail_index"), "Use as index"),
          htmltools::tagAppendAttributes(
            shiny::modalButton("Close"),
            class = "record-details-close"
          )
        )
      ))
    }

    shiny::observeEvent(input$details, open_details(input$details))

    output$source_detail <- DT::renderDT(
      {
        shiny::req(valid_id(detail_id()))
        position <- match(detail_id(), records()$record_id)
        raw <- dataset()$raw[position, , drop = FALSE]

        DT::datatable(
          data.frame(
            Field = names(raw),
            Value = vapply(raw, workflow_value, character(1))
          ),
          rownames = FALSE,
          escape = TRUE,
          selection = "none",
          options = list(pageLength = 10, scrollX = TRUE, ordering = FALSE)
        )
      },
      server = TRUE
    )

    shiny::observeEvent(input$save_review, {
      id <- detail_id()
      shiny::req(valid_id(id))

      s <- state()
      review <- s$reviews[[id]]
      if (is.null(review)) {
        review <- list()
      }

      review$status <- input$review_status
      review$notes <- input$review_notes
      review$updated_at <- as.character(Sys.time())
      review$rule_version <- "demo-relevance-1"

      s$reviews[[id]] <- review
      commit(s)
      shiny::removeModal()
    })

    set_index <- function(id) {
      shiny::req(valid_id(id))
      index_id(id)
      shiny::removeModal()
      bslib::nav_select(
        session$ns("workspace"),
        selected = "investigation",
        session = session
      )
    }

    shiny::observeEvent(input$index, set_index(input$index))
    shiny::observeEvent(input$detail_index, set_index(detail_id()))

    exclusion_target <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$exclude, {
      shiny::req(valid_id(input$exclude))
      id <- input$exclude

      s <- state()
      review <- s$reviews[[id]]
      if (is.null(review)) {
        review <- list()
      }

      if (isTRUE(review$excluded)) {
        review$excluded <- FALSE
        review$updated_at <- as.character(Sys.time())
        s$reviews[[id]] <- review
        commit(s)
        return()
      }

      exclusion_target(id)

      shiny::showModal(shiny::modalDialog(
        title = "Exclude from surveillance view",
        shiny::textAreaInput(
          session$ns("exclusion_reason"),
          "Reason",
          rows = 3
        ),
        shiny::tags$p("Cohort memberships and source records are unchanged."),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_exclusion"), "Exclude")
        )
      ))
    })

    shiny::observeEvent(input$confirm_exclusion, {
      id <- exclusion_target()
      shiny::req(valid_id(id))

      s <- state()
      review <- s$reviews[[id]]
      if (is.null(review)) {
        review <- list()
      }

      review$excluded <- TRUE
      review$exclusion_reason <- input$exclusion_reason
      review$updated_at <- as.character(Sys.time())

      s$reviews[[id]] <- review
      commit(s)
      shiny::removeModal()
    })

    shiny::observeEvent(input$undo, {
      previous <- undo_state()
      shiny::req(previous)

      commit(previous, remember = FALSE)
      undo_state(NULL)
      shiny::showNotification("Last workflow action undone.")
    })

    reset_filters <- function() {
      data <- base_records()
      dates <- data$event_date[!is.na(data$event_date)]

      if (length(dates)) {
        shiny::updateDateRangeInput(
          session,
          "dates",
          start = min(dates),
          end = max(dates)
        )
      }

      shiny::updateCheckboxInput(session, "missing_dates", value = TRUE)
      shiny::updateCheckboxInput(session, "age_enabled", value = FALSE)
      shiny::updateNumericInput(session, "age_min", value = 0)
      shiny::updateNumericInput(session, "age_max", value = 24)
      shiny::updateCheckboxInput(session, "missing_age", value = TRUE)
      shiny::updateSelectizeInput(session, "facilities", selected = character())
      shiny::updateSelectizeInput(session, "zips", selected = character())
      shiny::updateTextInput(session, "query", value = "")
      shiny::updateSelectInput(session, "flag_filter", selected = "all")
      shiny::updateSelectInput(session, "status", selected = "all")
      shiny::updateSelectInput(session, "exclusion", selected = "active")
    }

    shiny::observeEvent(input$reset, reset_filters())

    current_view <- function() {
      list(
        dates = as.character(input$dates),
        missing_dates = input$missing_dates,
        age_enabled = input$age_enabled,
        age_min = input$age_min,
        age_max = input$age_max,
        missing_age = input$missing_age,
        facilities = input$facilities,
        zips = input$zips,
        query = input$query,
        flag_filter = input$flag_filter,
        status = input$status,
        exclusion = input$exclusion,
        recent_first = input$recent_first,
        columns = input$columns
      )
    }

    shiny::observe({
      names <- names(views())
      selected <- shiny::isolate(input$view)
      if (!selected %in% names) {
        selected <- if (length(names)) names[[1L]] else ""
      }

      shiny::updateSelectInput(
        session,
        "view",
        choices = as.list(names),
        selected = selected
      )
    })

    shiny::observeEvent(input$save_view, {
      shiny::req(dataset())

      shiny::showModal(shiny::modalDialog(
        title = "Save current view",
        shiny::textInput(session$ns("view_name"), "Name"),
        shiny::tags$p(
          "Using an existing name replaces that saved configuration."
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_view"), "Save")
        )
      ))
    })

    shiny::observeEvent(input$confirm_view, {
      name <- trimws(input$view_name)
      shiny::req(nzchar(name))

      next_views <- views()
      next_views[[name]] <- current_view()

      workflow_write_views(next_views, views_path)
      views(next_views)
      shiny::removeModal()
    })

    shiny::observeEvent(input$load_view, {
      shiny::req(dataset())
      view <- views()[[input$view]]
      shiny::req(view)

      flatten <- function(x) unlist(x, use.names = FALSE)

      dates <- as.Date(flatten(view$dates))
      if (length(dates) == 2L) {
        shiny::updateDateRangeInput(
          session,
          "dates",
          start = dates[1],
          end = dates[2]
        )
      }

      for (name in c(
        "missing_dates",
        "age_enabled",
        "missing_age",
        "recent_first"
      )) {
        shiny::updateCheckboxInput(session, name, value = isTRUE(view[[name]]))
      }

      shiny::updateNumericInput(session, "age_min", value = view$age_min)
      shiny::updateNumericInput(session, "age_max", value = view$age_max)

      for (name in c("facilities", "zips", "columns")) {
        shiny::updateSelectizeInput(
          session,
          name,
          selected = flatten(view[[name]])
        )
      }

      shiny::updateTextInput(session, "query", value = view$query %||% "")

      for (name in c("flag_filter", "status", "exclusion")) {
        shiny::updateSelectInput(session, name, selected = view[[name]])
      }
    })

    shiny::observeEvent(input$delete_view, {
      shiny::req(nzchar(input$view))
      next_views <- views()
      next_views[[input$view]] <- NULL
      workflow_write_views(next_views, views_path)
      views(next_views)
    })

    output$issues <- DT::renderDT(
      {
        shiny::req(dataset())
        DT::datatable(dataset()$issues, rownames = FALSE, escape = TRUE)
      },
      server = TRUE
    )

    cohort_builder_server(
      "cohorts",
      records = records,
      index_id = index_id,
      state = state,
      commit = commit,
      open_details = open_details
    )
  })
}