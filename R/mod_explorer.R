# R/mod_explorer.R

explorer_ui <- function(id) {
  ns <- NS(id)

  tagList(
    bslib::card(
      bslib::card_header(
        tags$div(
          class = "explorer-heading",
          tags$strong("MSSS Record Explorer"),
          textOutput(ns("record_count"))
        )
      ),

      uiOutput(ns("empty_state")),

      conditionalPanel(
        condition = sprintf(
          "output['%s'] === true",
          ns("has_dataset")
        ),

        tags$p(
          class = "small text-muted",
          "Search, filter, or sort the records below. ",
          "Check a record in the Index case column to open ",
          "the investigation cohort builder."
        ),

        selectizeInput(
          inputId = ns("columns"),
          label = "Visible columns",
          choices = NULL,
          multiple = TRUE,
          options = list(
            plugins = list("remove_button")
          )
        ),

        DT::DTOutput(ns("table")),

        tags$details(
          class = "upload-details",

          tags$summary("Data quality and supplemental uploads"),

          uiOutput(ns("supplemental_status")),

          DT::DTOutput(ns("validation"))
        )
      )
    )
  )
}

explorer_server <- function(id, dataset) {
  moduleServer(id, function(input, output, session) {
    selected_id <- reactiveVal(NULL)

    available_fields <- reactive({
      req(dataset())

      setdiff(
        names(dataset()$standard),
        "record_id"
      )
    })

    observeEvent(
      dataset(),
      {
        selected_id(NULL)

        if (is.null(dataset())) {
          updateSelectizeInput(
            session,
            "columns",
            choices = character(),
            selected = character(),
            server = TRUE
          )

          return()
        }

        defaults <- c(
          "event_datetime",
          "age_years",
          "facility",
          "complaint",
          "home_zip",
          "sex"
        )

        updateSelectizeInput(
          session,
          "columns",
          choices = available_fields(),
          selected = intersect(
            defaults,
            available_fields()
          ),
          server = TRUE
        )
      },
      ignoreNULL = FALSE
    )

    output$has_dataset <- reactive({
      !is.null(dataset())
    })

    outputOptions(
      output,
      "has_dataset",
      suspendWhenHidden = FALSE
    )

    output$empty_state <- renderUI({
      if (!is.null(dataset())) {
        return(NULL)
      }

      tags$div(
        class = "explorer-empty",

        tags$h4("Start with an MSSS file"),

        tags$p(
          "Use “Upload new MSSS file” above to load records ",
          "into the explorer."
        )
      )
    })

    output$record_count <- renderText({
      if (is.null(dataset())) {
        return("")
      }

      paste(
        format(
          nrow(dataset()$standard),
          big.mark = ","
        ),
        "records"
      )
    })

    displayed_records <- reactive({
      req(dataset())

      columns <- intersect(
        input$columns,
        available_fields()
      )

      records <- dataset()$standard |>
        dplyr::select(
          dplyr::all_of(
            c("record_id", columns)
          )
        )

      if ("event_datetime" %in% names(records)) {
        records$event_datetime <- pretty_datetime(
          records$event_datetime,
          timezone = dataset()$metadata$timezone
        )
      }

      active_id <- selected_id()

      checkboxes <- purrr::map_chr(
        records$record_id,
        function(record_id) {
          escaped_id <- as.character(
            htmltools::htmlEscape(
              record_id,
              attribute = TRUE
            )
          )

          checked <- if (
            !is.null(active_id) &&
              identical(record_id, active_id)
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
            'aria-label="Select index case ',
            escaped_id,
            '"',
            checked,
            ">"
          )
        }
      )

      dplyr::bind_cols(
        tibble::tibble(
          `Index case` = checkboxes
        ),
        records
      )
    })

    output$table <- DT::renderDT(
      {
        req(dataset())

        input_name <- jsonlite::toJSON(
          session$ns("index_case"),
          auto_unbox = TRUE
        )

        callback <- DT::JS(
          sprintf(
            "
          table.on(
            'change.miIndexCase',
            'input.index-case-checkbox',
            function() {
              var checked = this.checked;
              var recordId = $(this).attr('data-record-id');

              table.$('input.index-case-checkbox')
                .not(this)
                .prop('checked', false);

              Shiny.setInputValue(
                %s,
                checked ? recordId : null,
                {priority: 'event'}
              );
            }
          );
          ",
            input_name
          )
        )

        DT::datatable(
          displayed_records(),
          rownames = FALSE,

          # Only checkbox HTML is rendered as HTML.
          # All source/standardized values remain escaped.
          escape = seq.int(
            2L,
            ncol(displayed_records())
          ),

          filter = "top",
          selection = "none",
          callback = callback,

          options = list(
            pageLength = 15,
            lengthMenu = c(10, 15, 25, 50, 100),
            scrollX = TRUE,
            autoWidth = TRUE,

            # Default ordering: record_id, not checkbox HTML.
            order = list(
              list(1, "asc")
            ),

            columnDefs = list(
              list(
                targets = 0,
                orderable = FALSE,
                searchable = FALSE,
                className = "index-case-cell",
                width = "85px"
              ),

              list(
                targets = "_all",
                className = "explorer-cell"
              )
            )
          )
        )
      },
      server = TRUE
    )

    index_record <- reactive({
      req(dataset())
      req(selected_id())

      position <- match(
        selected_id(),
        dataset()$standard$record_id
      )

      req(!is.na(position))

      list(
        standard = dataset()$standard[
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
    })

    show_investigation_builder <- function() {
      record <- index_record()$standard

      display_value <- function(value) {
        if (length(value) == 0L || is.na(value[[1L]])) {
          "Not available"
        } else {
          as.character(value[[1L]])
        }
      }

      showModal(
        modalDialog(
          title = "Investigation cohort builder",
          size = "l",
          easyClose = TRUE,

          tags$div(
            class = "index-case-summary",

            tags$h5("Selected index case"),

            tags$p(
              class = "record-id-label",
              record$record_id[[1L]]
            ),

            tags$div(
              class = "index-summary-grid",

              tags$div(
                tags$strong("Encounter"),
                tags$div(
                  pretty_datetime(
                    record$event_datetime,
                    dataset()$metadata$timezone
                  )
                )
              ),

              tags$div(
                tags$strong("Age"),
                tags$div(
                  display_value(record$age_years)
                )
              ),

              tags$div(
                tags$strong("Facility"),
                tags$div(
                  display_value(record$facility)
                )
              ),

              tags$div(
                tags$strong("ZIP"),
                tags$div(
                  display_value(record$home_zip)
                )
              )
            )
          ),

          tags$details(
            tags$summary("Review the full index record"),

            tags$h6("Clinical narrative"),

            tags$pre(
              class = "narrative-panel",
              display_value(record$narrative)
            ),

            DT::DTOutput(
              session$ns("index_source")
            )
          ),

          tags$hr(),

          tags$h5("Find similar records"),

          tags$p(
            class = "small text-muted",
            "Preview of the upcoming similarity workflow. ",
            "These controls do not yet search or change the dataset."
          ),

          checkboxGroupInput(
            inputId = session$ns("similarity_options"),
            label = "Similarity criteria",
            choices = c(
              "Similar age" = "age",
              "Nearby encounter date" = "date",
              "Same facility" = "facility",
              "Same home ZIP code" = "zip",
              "Same ICD-10 code" = "icd"
            ),
            selected = c("age", "date")
          ),

          bslib::layout_columns(
            col_widths = c(6, 6),

            numericInput(
              inputId = session$ns("age_tolerance"),
              label = "Age difference — years",
              value = 2,
              min = 0,
              step = 1
            ),

            numericInput(
              inputId = session$ns("date_tolerance"),
              label = "Encounter window — days",
              value = 30,
              min = 0,
              step = 1
            )
          ),

          tags$button(
            type = "button",
            class = "btn btn-outline-primary",
            disabled = "disabled",
            "Find similar records — coming next"
          ),

          tags$hr(),

          tags$h5("Investigation cohort"),

          tags$p(
            "No cohort has been created. ",
            "The index case has been selected for exploration, ",
            "but no records have been added to a cohort."
          ),

          tags$p(
            class = "small text-muted",
            "The next implementation will display candidate records ",
            "with green plus controls for adding them to a named cohort."
          ),

          footer = modalButton("Back to explorer")
        )
      )
    }

    observeEvent(
      input$index_case,
      {
        if (is.null(dataset())) {
          return()
        }

        record_id <- input$index_case

        if (is.null(record_id)) {
          selected_id(NULL)
          return()
        }

        if (
          !is.character(record_id) ||
            length(record_id) != 1L ||
            !record_id %in% dataset()$standard$record_id
        ) {
          return()
        }

        selected_id(record_id)

        show_investigation_builder()
      },
      ignoreNULL = FALSE
    )

    output$index_source <- DT::renderDT(
      {
        source <- index_record()$raw

        detail <- tibble::tibble(
          Field = names(source),

          Value = purrr::map_chr(
            source,
            function(value) {
              if (is.na(value[[1L]])) {
                "(missing)"
              } else {
                as.character(value[[1L]])
              }
            }
          )
        )

        DT::datatable(
          detail,
          rownames = FALSE,
          escape = TRUE,
          selection = "none",

          options = list(
            pageLength = 8,
            searching = TRUE,
            ordering = FALSE,
            scrollX = TRUE
          )
        )
      },
      server = TRUE
    )

    output$validation <- DT::renderDT(
      {
        req(dataset())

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

    output$supplemental_status <- renderUI({
      req(dataset())

      supplemental <- dataset()$supplemental

      if (length(supplemental) == 0L) {
        return(
          tags$p(
            class = "small text-muted",
            "No supplemental files were selected."
          )
        )
      }

      tagList(
        tags$p(
          "Supplemental files selected but not yet parsed or linked:"
        ),

        tags$ul(
          lapply(
            supplemental,
            function(file) {
              tags$li(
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
