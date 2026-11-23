# app.R

required_packages <- c(
  "shiny",
  "bslib",
  "DT",
  "dplyr",
  "purrr",
  "tibble",
  "stringr",
  "readr",
  "readxl",
  "lubridate",
  "digest",
  "htmltools",
  "jsonlite"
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
    "Install the following packages: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

library(shiny)

options(shiny.maxRequestSize = 30 * 1024^2)

source("R/helpers.R", local = TRUE)
source("R/ingestion.R", local = TRUE)
source("R/mod_upload.R", local = TRUE)
source("R/mod_explorer.R", local = TRUE)

ui <- bslib::page_fluid(
  title = "MI-Support Explorer",

  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),

  tags$head(
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    )
  ),

  tags$header(
    class = "app-toolbar",

    tags$div(
      class = "app-brand",

      if (file.exists("www/logo.png")) {
        tags$img(
          src = "logo.png",
          alt = "Livingston County Health Department",
          class = "department-logo"
        )
      },

      tags$div(
        tags$h3("MI-Support Explorer"),
        tags$p("Livingston County surveillance record review")
      )
    ),

    upload_ui("upload")
  ),

  tags$div(
    class = "application-notice",
    "Authorized surveillance use only. ",
    "Record similarity supports review; it does not establish individual ",
    "risk or social connectedness."
  ),

  explorer_ui("explorer")
)

server <- function(input, output, session) {
  dataset <- upload_server("upload")

  explorer_server(
    id = "explorer",
    dataset = dataset
  )
}

shinyApp(ui, server)
