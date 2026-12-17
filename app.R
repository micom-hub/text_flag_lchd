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
  "jsonlite",
  "yaml",
  "plotly",
  "igraph"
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

# all the helpers. I think shiny might do this anyway but to be safe
source("R/helpers.R", local = TRUE)
source("R/ingestion.R", local = TRUE)
source("R/workflow_helpers.R", local = TRUE)
source("R/mod_upload.R", local = TRUE)
source("R/cohort_graph_helpers.R", local = TRUE)
source("R/mod_cohort_builder.R", local = TRUE)
source("R/mod_explorer.R", local = TRUE)

colors <- workflow_colors("aesthetics.yaml")

ui <- bslib::page_fluid(
  title = "MI-Support Explorer",

  theme = bslib::bs_theme(
    version = 5,
    primary = colors$primary,
    secondary = colors$secondary,
    "body-bg" = "#FFFFFF"
  ),

  tags$head(
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    ),

    tags$style(
      htmltools::HTML(
        sprintf(
          ":root {
        --workflow-primary: %s;
        --workflow-secondary: %s;
        --workflow-tertiary: %s;
      }",
          colors$primary,
          colors$secondary,
          colors$tertiary
        )
      )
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

  explorer_ui("explorer")
)

server <- function(input, output, session) {
  dataset <- upload_server("upload")
t
  explorer_server(
    id = "explorer",
    dataset = dataset
  )
}

shinyApp(ui, server)
