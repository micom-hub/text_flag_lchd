# R/mod_upload.R

upload_ui <- function(id) {
  ns <- NS(id)

  tags$div(
    class = "upload-toolbar",

    actionButton(
      inputId = ns("open"),
      label = "Upload new MSSS file",
      icon = icon("upload"),
      class = "btn-outline-primary btn-sm"
    ),

    textOutput(ns("loaded_status"))
  )
}

upload_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    state <- reactiveValues(
      dataset = NULL,
      pending_file = NULL,
      sheets = character(),
      error = NULL
    )

    open_upload_modal <- function() {
      # Each opening starts a fresh replacement workflow.
      # The currently loaded dataset is retained until a new import succeeds.
      state$pending_file <- NULL
      state$sheets <- character()
      state$error <- NULL

      showModal(
        modalDialog(
          title = "Load surveillance data",
          size = "l",
          easyClose = FALSE,

          tags$p(
            "Upload your MSSS file to begin reviewing records."
          ),

          fileInput(
            inputId = session$ns("msss_file"),
            label = "MSSS data — required",
            accept = c(".csv", ".xlsx", ".xls"),
            multiple = FALSE,
            buttonLabel = "Browse…"
          ),

          uiOutput(session$ns("worksheet")),

          tags$details(
            class = "supplemental-section",

            tags$summary("Add supplemental data — optional"),

            tags$div(
              class = "supplemental-content",

              tags$p(
                class = "small text-muted",
                "These files can be selected now, but linkage is not yet ",
                "implemented. They will not change the MSSS record table."
              ),

              fileInput(
                inputId = session$ns("me_file"),
                label = "Medical examiner data",
                accept = c(".csv", ".xlsx", ".xls"),
                multiple = FALSE
              ),

              fileInput(
                inputId = session$ns("ems_file"),
                label = "EMS data",
                accept = c(".csv", ".xlsx", ".xls"),
                multiple = FALSE
              )
            )
          ),

          tags$p(
            class = "small text-muted",
            "Maximum size: 30 MB per file. ",
            "MSSS timestamps use America/Detroit; calculated age is ",
            "interpreted as years."
          ),

          uiOutput(session$ns("upload_feedback")),

          footer = tagList(
            modalButton("Cancel"),

            actionButton(
              inputId = session$ns("load"),
              label = "Open explorer",
              icon = icon("table"),
              class = "btn-primary"
            )
          )
        )
      )
    }

    # Open the upload modal after the initial page has reached the browser.
    session$onFlushed(
      function() {
        open_upload_modal()
      },
      once = TRUE
    )

    observeEvent(input$open, {
      open_upload_modal()
    })

    observeEvent(input$msss_file, {
      state$error <- NULL
      state$pending_file <- NULL
      state$sheets <- character()

      req(input$msss_file)

      file <- input$msss_file

      extension <- tolower(
        tools::file_ext(file$name[[1L]])
      )

      if (!extension %in% c("csv", "xlsx", "xls")) {
        state$error <- "Please select a CSV, XLSX, or XLS file."
        return()
      }

      if (file$size[[1L]] > 30 * 1024^2) {
        state$error <- "The MSSS file exceeds the 30 MB limit."
        return()
      }

      tryCatch(
        {
          if (extension %in% c("xlsx", "xls")) {
            sheets <- readxl::excel_sheets(
              file$datapath[[1L]]
            )

            if (length(sheets) == 0L) {
              stop_import(
                "The Excel file contains no readable worksheets."
              )
            }

            state$sheets <- sheets
          }

          state$pending_file <- list(
            path = file$datapath[[1L]],
            filename = basename(file$name[[1L]]),
            extension = extension
          )
        },

        error = function(error) {
          state$error <- safe_error_message(
            error,
            "The selected file could not be read."
          )
        }
      )
    })

    output$worksheet <- renderUI({
      if (length(state$sheets) <= 1L) {
        return(NULL)
      }

      selectInput(
        inputId = session$ns("sheet"),
        label = "MSSS worksheet",
        choices = state$sheets,
        selected = state$sheets[[1L]]
      )
    })

    output$upload_feedback <- renderUI({
      if (is.null(state$error)) {
        return(NULL)
      }

      tags$div(
        class = "alert alert-danger",
        role = "alert",
        state$error
      )
    })

    supplemental_metadata <- function(file, source) {
      if (is.null(file)) {
        return(NULL)
      }

      extension <- tolower(
        tools::file_ext(file$name[[1L]])
      )

      if (!extension %in% c("csv", "xlsx", "xls")) {
        stop_import(
          paste(
            source,
            "data must be a CSV, XLSX, or XLS file."
          )
        )
      }

      if (file$size[[1L]] > 30 * 1024^2) {
        stop_import(
          paste(
            source,
            "data exceeds the 30 MB limit."
          )
        )
      }

      list(
        source = source,
        filename = basename(file$name[[1L]]),
        bytes = file$size[[1L]],
        status = "Staged only; not parsed or linked",

        # Shiny-managed temporary file, not durable storage.
        temporary_path = file$datapath[[1L]]
      )
    }

    observeEvent(input$load, {
      state$error <- NULL

      if (is.null(state$pending_file)) {
        state$error <- "Select an MSSS file before opening the explorer."
        return()
      }

      info <- state$pending_file

      sheet <- NULL

      if (length(state$sheets) == 1L) {
        sheet <- state$sheets[[1L]]
      } else if (length(state$sheets) > 1L) {
        if (
          is.null(input$sheet) ||
            !input$sheet %in% state$sheets
        ) {
          state$error <- "Select the MSSS worksheet."
          return()
        }

        sheet <- input$sheet
      }

      result <- tryCatch(
        withProgress(
          message = "Preparing surveillance data",
          value = 0,
          {
            incProgress(0.15, detail = "Reading MSSS")

            raw <- read_source_file(
              path = info$path,
              extension = info$extension,
              sheet = sheet
            )

            config <- msss_source_config()

            mapping <- fixed_msss_mapping(
              columns = names(raw)
            )

            incProgress(0.30, detail = "Validating records")

            prepared <- build_msss_dataset(
              raw = raw,
              mapping = mapping,
              file_hash = digest::digest(
                object = info$path,
                algo = "sha256",
                file = TRUE
              ),
              filename = info$filename,
              sheet = sheet,
              timezone = config$timezone,
              age_interpretation = config$age_interpretation
            )

            if (isTRUE(prepared$ok)) {
              prepared$data$supplemental <- Filter(
                Negate(is.null),

                list(
                  supplemental_metadata(
                    input$me_file,
                    "Medical examiner"
                  ),

                  supplemental_metadata(
                    input$ems_file,
                    "EMS"
                  )
                )
              )
            }

            incProgress(0.55, detail = "Finished")

            prepared
          }
        ),

        error = function(error) {
          state$error <- safe_error_message(
            error,
            paste(
              "The dataset could not be prepared.",
              "Check that the file is a standard MSSS export."
            )
          )

          NULL
        }
      )

      if (is.null(result)) {
        return()
      }

      if (!isTRUE(result$ok)) {
        messages <- result$issues |>
          dplyr::filter(.data$severity == "error") |>
          dplyr::pull("message")

        state$error <- paste(
          messages,
          collapse = " "
        )

        return()
      }

      # Commit the replacement only after successful preparation.
      state$dataset <- result$data

      removeModal()

      showNotification(
        paste(
          format(
            nrow(result$data$standard),
            big.mark = ","
          ),
          "MSSS records loaded."
        ),
        type = "message",
        duration = 5
      )
    })

    output$loaded_status <- renderText({
      if (is.null(state$dataset)) {
        return("No dataset loaded")
      }

      state$dataset$metadata$filename
    })

    reactive(state$dataset)
  })
}
