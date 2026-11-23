# R/mod_explorer.R
#
# Enhanced MSSS record exploration.
#
# Required packages:
#   shiny, bslib, DT, dplyr, purrr, tibble,
#   htmltools, jsonlite
#
# Required helper:
#   pretty_datetime()
#
# Expected dataset structure:
#   dataset()$standard
#   dataset()$raw
#   dataset()$issues
#   dataset()$metadata$timezone
#
# The standardized and original source tables must retain matching
# row order.
#
# Record Number is a display label:
#   - assigned chronologically across the complete imported dataset;
#   - missing encounter timestamps appear at the end;
#   - ties retain source-row order;
#   - filters do not renumber records.
#
# Internal record_id values continue to identify records for actions.


# ==================================================================
# UI
# ==================================================================

explorer_ui <- function(id) {
  ns <- shiny::NS(id)

  # Scope styling to this explorer and its record-details modal.
  explorer_selector <- paste0("#", ns("container"))
  details_selector <- paste0("#", ns("record_details_content"))

  scoped_css <- paste0(
    explorer_selector,
    " .record-detail-button {
      display: inline-flex;
      align-items: center;
      justify-content: center;
      padding: 0.35rem 0.8rem;
      border: 1.5px solid #000000 !important;
      border-radius: 8px !important;
      color: #000000 !important;
      background-color: #ffffff !important;
      font-weight: 600;
      line-height: 1.25;
      white-space: nowrap;
      cursor: pointer;
    }

    ",
    explorer_selector,
    " .record-detail-button:hover,
    ",
    explorer_selector,
    " .record-detail-button:active {
      color: #ffffff !important;
      background-color: #000000 !important;
    }

    ",
    details_selector,
    " .record-detail-text {
      display: block;
      box-sizing: border-box;
      width: 100%;
      min-width: 0;
      max-width: 100%;
      height: auto;
      max-height: none;
      white-space: pre-wrap;
      overflow-wrap: anywhere;
      word-break: normal;
      overflow: visible;
      padding: 1rem;
      line-height: 1.5;
      font-family: inherit;
      color: #212529;
      background-color: #f5f6f7;
      border: 1px solid #ced4da;
      border-radius: 4px;
    }

    ",
    details_selector,
    " .complaint-panel {
      background-color: #eef3f8;
      border-color: #c7d5e3;
    }

    #shiny-modal .record-details-close {
      color: #782020 !important;
      background-color: #fbe4e4 !important;
      border: 1px solid #d99b9b !important;
      border-radius: 6px;
    }

    #shiny-modal .record-details-close:hover,
    #shiny-modal .record-details-close:active {
      color: #601919 !important;
      background-color: #f5cece !important;
      border-color: #bf7777 !important;
    }

    ",
    details_selector,
    " table.dataTable td {
      white-space: normal;
      overflow-wrap: anywhere;
    }"
  )

  shiny::tagList(
    shiny::tags$style(
      htmltools::HTML(scoped_css)
    ),

    shiny::tags$div(
      id = ns("container"),

      shiny::uiOutput(ns("empty_state")),

      shiny::conditionalPanel(
        condition = sprintf(
          "output['%s'] === true",
          ns("has_dataset")
        ),

        bslib::card(
          bslib::card_header(
            shiny::tags$div(
              class = "explorer-heading",
              shiny::tags$strong("MSSS Record Explorer"),
              shiny::textOutput(ns("record_count"))
            )
          ),

          bslib::layout_columns(
            col_widths = c(3, 9),

            shiny::tags$aside(
              class = "explorer-filters",
              `aria-label` = "Record filters",

              shiny::tags$h5("Filters"),

              shiny::uiOutput(ns("filters_ui")),

              shiny::actionButton(
                inputId = ns("reset_filters"),
                label = "Reset filters",
                class = "btn-outline-secondary btn-sm"
              ),

              shiny::tags$p(
                class = "small text-muted mt-3",
                "Filters affect this view only. ",
                "No source records are removed."
              )
            ),

            shiny::tags$div(
              class = "explorer-main",

              shiny::tags$p(
                class = "small text-muted",
                "Open Details to review a complete record. ",
                "Check Index to explore an investigation around that record."
              ),

              shiny::tags$details(
                class = "column-options",

                shiny::tags$summary("Choose table columns"),

                shiny::selectizeInput(
                  inputId = ns("columns"),
                  label = "Visible fields",
                  choices = NULL,
                  multiple = TRUE,
                  options = list(
                    plugins = list("remove_button")
                  )
                )
              ),

              DT::DTOutput(ns("table")),

              shiny::tags$details(
                class = "upload-details",

                shiny::tags$summary("Import details"),

                shiny::uiOutput(ns("supplemental_status")),

                DT::DTOutput(ns("validation"))
              )
            )
          )
        )
      )
    )
  )
}


# ==================================================================
# SERVER
# ==================================================================

explorer_server <- function(id, dataset) {
  shiny::moduleServer(id, function(input, output, session) {
    detail_id <- shiny::reactiveVal(NULL)
    index_id <- shiny::reactiveVal(NULL)

    field_labels <- c(
      record_id = "Record ID",
      record_number = "Record Number",
      event_datetime = "Encounter",
      event_date = "Encounter date",
      age_years = "Age (years)",
      facility = "Facility",
      facility_code = "Facility code",
      complaint = "Current complaint",
      initial_complaint = "Initial complaint",
      narrative = "Clinical narrative",
      diagnosis = "Diagnosis",
      encounter_reason = "Encounter reason",
      home_zip = "Assigned/home ZIP",
      reported_zip = "Reported ZIP",
      sex = "Sex / gender",
      race = "Race",
      ethnicity = "Ethnicity",
      source_type = "Source",
      source_row = "Source row",
      exact_duplicate_source_row = "Exact source duplicate"
    )

    readable_label <- function(fields) {
      labels <- unname(field_labels[fields])
      missing <- is.na(labels)
      labels[missing] <- fields[missing]
      labels
    }

    # --------------------------------------------------------------
    # Chronological record numbering
    # --------------------------------------------------------------

    numbered_records <- shiny::reactive({
      shiny::req(dataset())

      records <- dataset()$standard

      chronological_order <- order(
        records$event_datetime,
        seq_len(nrow(records)),
        na.last = TRUE
      )

      records |>
        dplyr::mutate(
          record_number = match(
            seq_len(nrow(records)),
            chronological_order
          )
        )
    })

    available_fields <- shiny::reactive({
      shiny::req(dataset())

      setdiff(
        names(numbered_records()),
        c("record_id", "record_number")
      )
    })

    date_bounds <- shiny::reactive({
      shiny::req(dataset())

      dates <- numbered_records()$event_date
      dates <- dates[!is.na(dates)]

      if (length(dates) == 0L) {
        return(NULL)
      }

      range(dates)
    })

    age_upper_bound <- shiny::reactive({
      shiny::req(dataset())

      ages <- numbered_records()$age_years
      ages <- ages[is.finite(ages)]

      if (length(ages) == 0L) {
        return(120)
      }

      max(1, ceiling(max(ages)))
    })

    # --------------------------------------------------------------
    # Dataset availability and defaults
    # --------------------------------------------------------------

    output$has_dataset <- shiny::reactive({
      !is.null(dataset())
    })

    shiny::outputOptions(
      output,
      "has_dataset",
      suspendWhenHidden = FALSE
    )

    output$empty_state <- shiny::renderUI({
      if (!is.null(dataset())) {
        return(NULL)
      }

      shiny::tags$div(
        class = "explorer-empty",

        shiny::tags$h4("Start with an MSSS file"),

        shiny::tags$p(
          "Use “Upload new MSSS file” above to load records."
        )
      )
    })

    shiny::observeEvent(
      dataset(),
      {
        detail_id(NULL)
        index_id(NULL)

        if (is.null(dataset())) {
          return()
        }

        fields <- available_fields()

        defaults <- c(
          "event_datetime",
          "age_years",
          "facility",
          "complaint",
          "home_zip",
          "sex"
        )

        # A named list maps display labels to underlying field names.
        choices <- stats::setNames(
          as.list(fields),
          readable_label(fields)
        )

        shiny::updateSelectizeInput(
          session,
          "columns",
          choices = choices,
          selected = intersect(defaults, fields),
          server = TRUE
        )
      },
      ignoreNULL = FALSE
    )

    # --------------------------------------------------------------
    # Built-in filter controls
    # --------------------------------------------------------------

    output$filters_ui <- shiny::renderUI({
      shiny::req(dataset())

      records <- numbered_records()
      bounds <- date_bounds()

      facilities <- sort(unique(
        records$facility[
          !is.na(records$facility) &
            records$facility != ""
        ]
      ))

      zips <- sort(unique(
        records$home_zip[
          !is.na(records$home_zip) &
            records$home_zip != ""
        ]
      ))

      shiny::tagList(
        if (!is.null(bounds)) {
          shiny::dateRangeInput(
            inputId = session$ns("date_range"),
            label = "Encounter dates",
            start = bounds[[1L]],
            end = bounds[[2L]],
            min = bounds[[1L]],
            max = bounds[[2L]]
          )
        } else {
          shiny::tags$p(
            class = "small text-muted",
            "No usable encounter dates are available."
          )
        },

        shiny::checkboxInput(
          inputId = session$ns("include_missing_dates"),
          label = "Include missing encounter dates",
          value = TRUE
        ),

        shiny::tags$hr(),

        shiny::checkboxInput(
          inputId = session$ns("apply_age"),
          label = "Filter by age",
          value = FALSE
        ),

        shiny::sliderInput(
          inputId = session$ns("age_range"),
          label = "Age range — years",
          min = 0,
          max = age_upper_bound(),
          value = c(0, age_upper_bound()),
          step = 1
        ),

        shiny::checkboxInput(
          inputId = session$ns("include_missing_age"),
          label = "Include missing ages",
          value = TRUE
        ),

        shiny::tags$hr(),

        shiny::selectizeInput(
          inputId = session$ns("facilities"),
          label = "Facility",
          choices = facilities,
          selected = character(),
          multiple = TRUE,
          options = list(
            placeholder = "All facilities",
            plugins = list("remove_button")
          )
        ),

        shiny::selectizeInput(
          inputId = session$ns("zips"),
          label = "Assigned/home ZIP",
          choices = zips,
          selected = character(),
          multiple = TRUE,
          options = list(
            placeholder = "All ZIP codes",
            plugins = list("remove_button")
          )
        ),

        shiny::tags$p(
          class = "small text-muted",
          "Selecting facilities or ZIP codes requires a matching value. ",
          "Records missing that selected field will not be displayed."
        )
      )
    })

    default_true <- function(value) {
      if (is.null(value)) {
        TRUE
      } else {
        isTRUE(value)
      }
    }

    # --------------------------------------------------------------
    # Apply filters without modifying the source dataset
    # --------------------------------------------------------------

    filtered_records <- shiny::reactive({
      shiny::req(dataset())

      records <- numbered_records()
      dates <- input$date_range

      if (length(dates) == 2L && !anyNA(dates)) {
        include_missing <- default_true(
          input$include_missing_dates
        )

        records <- records |>
          dplyr::filter(
            (!is.na(.data$event_date) &
              .data$event_date >= .env$dates[[1L]] &
              .data$event_date <= .env$dates[[2L]]) |
              (.env$include_missing &
                is.na(.data$event_date))
          )
      } else if (identical(input$include_missing_dates, FALSE)) {
        records <- records |>
          dplyr::filter(
            !is.na(.data$event_date)
          )
      }

      if (
        isTRUE(input$apply_age) &&
          length(input$age_range) == 2L &&
          !anyNA(input$age_range)
      ) {
        ages <- input$age_range

        include_missing <- default_true(
          input$include_missing_age
        )

        records <- records |>
          dplyr::filter(
            (!is.na(.data$age_years) &
              .data$age_years >= .env$ages[[1L]] &
              .data$age_years <= .env$ages[[2L]]) |
              (.env$include_missing &
                is.na(.data$age_years))
          )
      } else if (identical(input$include_missing_age, FALSE)) {
        records <- records |>
          dplyr::filter(
            !is.na(.data$age_years)
          )
      }

      if (length(input$facilities) > 0L) {
        selected_facilities <- input$facilities

        records <- records |>
          dplyr::filter(
            .data$facility %in% .env$selected_facilities
          )
      }

      if (length(input$zips) > 0L) {
        selected_zips <- input$zips

        records <- records |>
          dplyr::filter(
            .data$home_zip %in% .env$selected_zips
          )
      }

      records
    })

    # --------------------------------------------------------------
    # Prepare display fields and row controls
    # --------------------------------------------------------------

    table_data <- shiny::reactive({
      shiny::req(dataset())

      columns <- intersect(
        input$columns,
        available_fields()
      )

      filtered <- filtered_records()

      records <- filtered |>
        dplyr::select(
          dplyr::all_of(
            c("record_number", columns)
          )
        )

      if ("event_datetime" %in% names(records)) {
        records$event_datetime <- pretty_datetime(
          records$event_datetime,
          timezone = dataset()$metadata$timezone
        )
      }

      active_index <- index_id()

      # map_chr() returns character(0) when no records match.
      # This avoids creating phantom controls for an empty table.
      index_controls <- purrr::map_chr(
        seq_len(nrow(filtered)),
        function(row) {
          id <- filtered$record_id[[row]]
          number <- filtered$record_number[[row]]

          escaped_id <- as.character(
            htmltools::htmlEscape(
              id,
              attribute = TRUE
            )
          )

          checked <- if (
            !is.null(active_index) &&
              identical(id, active_index)
          ) {
            " checked"
          } else {
            ""
          }

          paste0(
            '<input type="checkbox" ',
            'class="index-case-checkbox" ',
            'data-record-id="',
            escaped_id,
            '" ',
            'aria-label="Select record ',
            number,
            ' as index case"',
            checked,
            ">"
          )
        }
      )

      detail_controls <- purrr::map_chr(
        seq_len(nrow(filtered)),
        function(row) {
          escaped_id <- as.character(
            htmltools::htmlEscape(
              filtered$record_id[[row]],
              attribute = TRUE
            )
          )

          number <- filtered$record_number[[row]]

          paste0(
            '<button type="button" ',
            'class="btn btn-sm record-detail-button" ',
            'data-record-id="',
            escaped_id,
            '" ',
            'aria-label="View details for record ',
            number,
            '">',
            "Details",
            "</button>"
          )
        }
      )

      dplyr::bind_cols(
        tibble::tibble(
          Index = index_controls,
          Review = detail_controls
        ),
        records
      )
    })

    # --------------------------------------------------------------
    # Main table
    # --------------------------------------------------------------

    output$record_count <- shiny::renderText({
      shiny::req(dataset())

      loaded <- nrow(numbered_records())
      filtered <- nrow(filtered_records())

      paste0(
        format(filtered, big.mark = ","),
        " match filters · ",
        format(loaded, big.mark = ","),
        " loaded"
      )
    })

    # DT's own footer reports the additional search-filtered count.
    # The heading reports the built-in filter count.
    output$table <- DT::renderDT(
      {
        shiny::req(dataset())

        displayed <- table_data()

        index_input <- jsonlite::toJSON(
          session$ns("index_case"),
          auto_unbox = TRUE
        )

        detail_input <- jsonlite::toJSON(
          session$ns("detail_record"),
          auto_unbox = TRUE
        )

        callback <- DT::JS(
          sprintf(
            "
          table.on(
            'change.miIndex',
            'input.index-case-checkbox',
            function() {
              var id = $(this).attr('data-record-id');

              table.$('input.index-case-checkbox')
                .not(this)
                .prop('checked', false);

              Shiny.setInputValue(
                %s,
                this.checked ? id : null,
                {priority: 'event'}
              );
            }
          );

          table.on(
            'click.miDetails',
            'button.record-detail-button',
            function() {
              Shiny.setInputValue(
                %s,
                $(this).attr('data-record-id'),
                {priority: 'event'}
              );
            }
          );
          ",
            index_input,
            detail_input
          )
        )

        labels <- c(
          "Index",
          "Review",
          readable_label(
            names(displayed)[-(1:2)]
          )
        )

        DT::datatable(
          displayed,
          colnames = labels,
          rownames = FALSE,

          # Render only generated row controls as HTML.
          # All record fields remain escaped.
          escape = seq.int(3L, ncol(displayed)),

          selection = "none",
          callback = callback,

          options = list(
            pageLength = 15,
            lengthMenu = c(15, 25, 50, 100),
            scrollX = TRUE,
            autoWidth = TRUE,

            # Zero-based column index:
            # Index = 0, Review = 1, Record Number = 2.
            order = list(
              list(2L, "asc")
            ),

            search = list(
              regex = FALSE,
              smart = TRUE
            ),

            columnDefs = list(
              list(
                targets = c(0, 1),
                orderable = FALSE,
                searchable = FALSE,
                className = "record-control-cell"
              ),

              list(
                targets = "_all",
                className = "explorer-cell"
              )
            ),

            language = list(
              search = "Search visible fields:",
              emptyTable = "No records match the selected filters.",
              zeroRecords = "No records match this search."
            )
          )
        )
      },
      server = TRUE
    )

    # --------------------------------------------------------------
    # Reset filters
    # --------------------------------------------------------------

    shiny::observeEvent(input$reset_filters, {
      shiny::req(dataset())

      bounds <- date_bounds()

      if (!is.null(bounds)) {
        shiny::updateDateRangeInput(
          session,
          "date_range",
          start = bounds[[1L]],
          end = bounds[[2L]]
        )
      }

      shiny::updateCheckboxInput(
        session,
        "include_missing_dates",
        value = TRUE
      )

      shiny::updateCheckboxInput(
        session,
        "apply_age",
        value = FALSE
      )

      shiny::updateSliderInput(
        session,
        "age_range",
        value = c(0, age_upper_bound())
      )

      shiny::updateCheckboxInput(
        session,
        "include_missing_age",
        value = TRUE
      )

      shiny::updateSelectizeInput(
        session,
        "facilities",
        selected = character()
      )

      shiny::updateSelectizeInput(
        session,
        "zips",
        selected = character()
      )

      proxy <- DT::dataTableProxy(
        "table",
        session = session
      )

      DT::updateSearch(
        proxy,
        keywords = list(
          global = ""
        )
      )
    })

    # --------------------------------------------------------------
    # Resolve records by internal ID
    # --------------------------------------------------------------

    valid_record_id <- function(id) {
      !is.null(dataset()) &&
        is.character(id) &&
        length(id) == 1L &&
        !is.na(id) &&
        id %in% dataset()$standard$record_id
    }

    get_record <- function(id) {
      shiny::req(valid_record_id(id))

      records <- numbered_records()

      position <- match(
        id,
        records$record_id
      )

      list(
        standard = records[
          position,
          ,
          drop = FALSE
        ],

        raw = dataset()$raw[
          position,
          ,
          drop = FALSE
        ]
      )
    }

    selected_detail <- shiny::reactive({
      get_record(detail_id())
    })

    display_value <- function(value) {
      if (
        length(value) == 0L ||
          is.na(value[[1L]])
      ) {
        return("Not available")
      }

      if (inherits(value, "POSIXt")) {
        return(
          pretty_datetime(
            value,
            timezone = dataset()$metadata$timezone
          )[[1L]]
        )
      }

      text <- as.character(value[[1L]])

      if (!nzchar(trimws(text))) {
        return("Not available")
      }

      text
    }

    summary_ui <- function(record) {
      shiny::tags$div(
        class = "index-case-summary",

        shiny::tags$h5(
          paste(
            "Record",
            record$record_number[[1L]]
          )
        ),

        shiny::tags$div(
          class = "index-summary-grid",

          shiny::tags$div(
            shiny::tags$strong("Encounter"),
            shiny::tags$div(
              display_value(record$event_datetime)
            )
          ),

          shiny::tags$div(
            shiny::tags$strong("Age"),
            shiny::tags$div(
              display_value(record$age_years)
            )
          ),

          shiny::tags$div(
            shiny::tags$strong("Facility"),
            shiny::tags$div(
              display_value(record$facility)
            )
          ),

          shiny::tags$div(
            shiny::tags$strong("Assigned/home ZIP"),
            shiny::tags$div(
              display_value(record$home_zip)
            )
          )
        )
      )
    }

    # --------------------------------------------------------------
    # Independent record-details modal
    # --------------------------------------------------------------

    show_record_details <- function(id) {
      detail_id(id)

      record <- get_record(id)$standard

      shiny::showModal(
        shiny::modalDialog(
          title = "Record details",
          size = "l",
          easyClose = TRUE,

          shiny::tags$div(
            id = session$ns("record_details_content"),

            summary_ui(record),

            shiny::tags$h5("Current complaint"),
            shiny::tags$pre(
              class = paste(
                "clinical-text-panel",
                "complaint-panel",
                "record-detail-text"
              ),
              display_value(record$complaint)
            ),

            shiny::tags$h5("Clinical narrative"),
            shiny::tags$pre(
              class = "narrative-panel record-detail-text",
              display_value(record$narrative)
            ),

            shiny::tags$h5("Diagnosis"),
            shiny::tags$pre(
              class = "clinical-text-panel record-detail-text",
              display_value(record$diagnosis)
            ),

            shiny::tags$h5("Encounter reason"),
            shiny::tags$pre(
              class = "clinical-text-panel record-detail-text",
              display_value(record$encounter_reason)
            ),

            shiny::tags$details(
              class = "mt-3",

              shiny::tags$summary(
                "Complete original source record"
              ),

              DT::DTOutput(
                session$ns("source_detail")
              )
            )
          ),

          footer = shiny::tagList(
            shiny::actionButton(
              inputId = session$ns("use_detail_as_index"),
              label = "Use as index case",
              class = "btn-primary"
            ),

            htmltools::tagAppendAttributes(
              shiny::modalButton("Close"),
              class = "record-details-close"
            )
          )
        )
      )
    }

    shiny::observeEvent(input$detail_record, {
      if (valid_record_id(input$detail_record)) {
        show_record_details(
          input$detail_record
        )
      }
    })

    output$source_detail <- DT::renderDT(
      {
        record <- selected_detail()$raw

        detail <- tibble::tibble(
          Source_field = names(record),

          Value = purrr::map_chr(
            record,
            display_value
          )
        )

        DT::datatable(
          detail,
          colnames = c("Source field", "Value"),
          rownames = FALSE,
          escape = TRUE,
          selection = "none",

          options = list(
            pageLength = 10,
            searching = TRUE,
            ordering = FALSE,
            scrollX = TRUE,
            autoWidth = FALSE
          )
        )
      },
      server = TRUE
    )

    # --------------------------------------------------------------
    # Investigation builder preview
    # --------------------------------------------------------------

    show_investigation_builder <- function(id) {
      record <- get_record(id)$standard

      shiny::showModal(
        shiny::modalDialog(
          title = "Investigation cohort builder",
          size = "l",
          easyClose = TRUE,

          summary_ui(record),

          shiny::tags$p(
            class = "small text-muted",
            "The index case is selected. Similarity searching and ",
            "cohort additions are not implemented yet."
          ),

          shiny::checkboxGroupInput(
            inputId = session$ns("similarity_options"),
            label = "Similarity criteria",

            choices = c(
              "Similar age" = "age",
              "Nearby encounter date" = "date",
              "Same facility" = "facility",
              "Same assigned/home ZIP" = "zip",
              "Same ICD-10 code" = "icd"
            ),

            selected = c("age", "date")
          ),

          bslib::layout_columns(
            col_widths = c(6, 6),

            shiny::numericInput(
              inputId = session$ns("age_tolerance"),
              label = "Age difference — years",
              value = 2,
              min = 0,
              step = 1
            ),

            shiny::numericInput(
              inputId = session$ns("date_tolerance"),
              label = "Encounter window — days",
              value = 30,
              min = 0,
              step = 1
            )
          ),

          shiny::tags$button(
            type = "button",
            class = "btn btn-outline-primary",
            disabled = "disabled",
            "Find similar records — coming next"
          ),

          shiny::tags$hr(),

          shiny::tags$h5("Investigation cohort"),

          shiny::tags$p(
            "No cohort has been created and no records have been added."
          ),

          footer = shiny::tagList(
            shiny::actionButton(
              inputId = session$ns("review_index"),
              label = "Review index record",
              class = "btn-outline-secondary"
            ),

            shiny::modalButton("Back to explorer")
          )
        )
      )
    }

    shiny::observeEvent(
      input$index_case,
      {
        id <- input$index_case

        if (is.null(id)) {
          index_id(NULL)
          return()
        }

        if (valid_record_id(id)) {
          index_id(id)
          show_investigation_builder(id)
        }
      },
      ignoreNULL = FALSE
    )

    shiny::observeEvent(input$use_detail_as_index, {
      id <- detail_id()

      if (valid_record_id(id)) {
        index_id(id)
        show_investigation_builder(id)
      }
    })

    shiny::observeEvent(input$review_index, {
      id <- index_id()

      if (valid_record_id(id)) {
        show_record_details(id)
      }
    })

    # --------------------------------------------------------------
    # Import diagnostics
    # --------------------------------------------------------------

    output$validation <- DT::renderDT(
      {
        shiny::req(dataset())

        DT::datatable(
          dataset()$issues,
          rownames = FALSE,
          escape = TRUE,
          selection = "none",

          options = list(
            pageLength = 8,
            searching = FALSE,
            ordering = FALSE,
            scrollX = TRUE
          )
        )
      },
      server = TRUE
    )

    output$supplemental_status <- shiny::renderUI({
      shiny::req(dataset())

      supplemental <- dataset()$supplemental

      if (length(supplemental) == 0L) {
        return(
          shiny::tags$p(
            class = "small text-muted",
            "No supplemental files were selected."
          )
        )
      }

      shiny::tagList(
        shiny::tags$p(
          "Supplemental uploads are staged only; ",
          "they have not been parsed or linked."
        ),

        shiny::tags$ul(
          lapply(
            supplemental,
            function(file) {
              shiny::tags$li(
                paste(
                  file$source,
                  "—",
                  file$filename
                )
              )
            }
          )
        )
      )
    })
  })
}