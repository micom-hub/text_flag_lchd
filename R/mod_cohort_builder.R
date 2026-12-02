# R/mod_cohort_builder.R

cohort_builder_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    bslib::card(
      bslib::card_header("Investigation workspace"),

      shiny::tags$p(
        class = "small text-muted",
        "Similarity supports review, not identity or risk determination."
      ),

      bslib::layout_columns(
        col_widths = c(8, 4),

        shiny::selectInput(ns("cohort"), "Active cohort", choices = NULL),

        shiny::actionButton(
          ns("new_cohort"),
          "New cohort",
          class = "btn-primary"
        )
      ),

      shiny::textOutput(ns("index_summary")),

      shiny::actionButton(ns("clear_index"), "Clear index"),
      shiny::actionButton(ns("add_index"), "Add index to cohort"),

      shiny::tags$hr(),

      shiny::selectInput(
        ns("preset"),
        "Similarity preset",
        choices = c(
          "Nearby age and time" = "nearby",
          "Same facility and ZIP" = "location",
          "Shared diagnosis and nearby time" = "diagnosis",
          "Custom" = "custom"
        )
      ),

      shiny::checkboxGroupInput(
        ns("criteria"),
        "Criteria",
        choices = c(
          "Age" = "age",
          "Encounter date" = "date",
          "Facility" = "facility",
          "Assigned/home ZIP" = "zip",
          "Shared ICD-10 code" = "icd",
          "Text terms" = "text"
        ),
        selected = c("age", "date")
      ),

      bslib::layout_columns(
        col_widths = c(6, 6),

        shiny::numericInput(ns("age"), "Age tolerance — years", 2, min = 0),
        shiny::numericInput(ns("days"), "Date tolerance — days", 30, min = 0)
      ),

      shiny::selectInput(
        ns("direction"),
        "Date direction",
        choices = c(
          "Either side" = "either",
          "Before" = "before",
          "After" = "after"
        )
      ),

      shiny::selectInput(
        ns("logic"),
        "Criteria logic",
        choices = c("All selected" = "all", "Any selected" = "any")
      ),

      shiny::textInput(
        ns("terms"),
        "Literal text terms — separate with semicolons"
      ),

      shiny::checkboxInput(
        ns("show_dismissed"),
        "Show dismissed candidates",
        FALSE
      ),
      shiny::checkboxInput(
        ns("include_excluded"),
        "Include surveillance-excluded records",
        FALSE
      ),

      shiny::tags$h5("Similar records"),
      shiny::textOutput(ns("candidate_count")),
      DT::DTOutput(ns("candidates")),

      shiny::actionButton(
        ns("bulk_add"),
        "Review bulk addition of displayed candidates",
        class = "btn-outline-primary"
      ),

      shiny::tags$hr(),

      shiny::tags$h5("Cohort membership"),
      shiny::textOutput(ns("membership_count")),
      DT::DTOutput(ns("members")),

      shiny::textAreaInput(ns("cohort_notes"), "Cohort notes", rows = 3),
      shiny::actionButton(ns("save_notes"), "Save cohort notes"),
      shiny::actionButton(ns("rename"), "Rename"),
      shiny::actionButton(ns("archive"), "Archive cohort"),

      shiny::tags$h5("Descriptive timeline"),
      shiny::plotOutput(ns("timeline"), height = "250px"),

      shiny::tags$p(
        class = "small text-muted",
        "Timeline describes encounter chronology; it does not identify clusters."
      ),

      shiny::downloadButton(ns("export"), "Download current cohort CSV")
    )
  )
}

cohort_builder_server <- function(
  id,
  records,
  index_id,
  state,
  commit,
  open_details
) {
  shiny::moduleServer(id, function(input, output, session) {
    pending_bulk <- shiny::reactiveVal(NULL)

    active <- shiny::reactive({
      state()$cohorts[[input$cohort]]
    })

    shiny::observe({
      cohorts <- state()$cohorts
      ids <- names(cohorts)
      ids <- ids[!vapply(cohorts, function(x) isTRUE(x$archived), logical(1))]

      choices <- stats::setNames(
        as.list(ids),
        vapply(cohorts[ids], function(x) x$name, character(1))
      )

      selected <- shiny::isolate(input$cohort)
      if (!selected %in% ids) {
        selected <- if (length(ids)) ids[[1L]] else ""
      }

      shiny::updateSelectInput(
        session,
        "cohort",
        choices = choices,
        selected = selected
      )
    })

    shiny::observeEvent(input$cohort, {
      cohort <- active()
      shiny::updateTextAreaInput(
        session,
        "cohort_notes",
        value = if (is.null(cohort$notes)) "" else cohort$notes
      )
    })

    shiny::observeEvent(input$new_cohort, {
      shiny::showModal(shiny::modalDialog(
        title = "Create investigation cohort",
        shiny::textInput(session$ns("new_name"), "Name"),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_new"), "Create")
        )
      ))
    })

    shiny::observeEvent(input$confirm_new, {
      name <- trimws(input$new_name)
      shiny::req(nzchar(name))

      s <- state()
      id <- paste0(
        "cohort_",
        digest::digest(
          list(Sys.time(), runif(1)),
          algo = "sha256"
        )
      )

      s$cohorts[[id]] <- list(
        name = name,
        notes = "",
        archived = FALSE,
        created_at = as.character(Sys.time()),
        members = list()
      )

      commit(s)
      shiny::removeModal()
      shiny::updateSelectInput(session, "cohort", selected = id)
    })

    shiny::observeEvent(input$preset, {
      if (input$preset == "custom") {
        return()
      }

      criteria <- switch(
        input$preset,
        nearby = c("age", "date"),
        location = c("facility", "zip"),
        diagnosis = c("icd", "date")
      )

      shiny::updateCheckboxGroupInput(session, "criteria", selected = criteria)
      shiny::updateSelectInput(session, "logic", selected = "all")
      shiny::updateNumericInput(session, "age", value = 2)
      shiny::updateNumericInput(session, "days", value = 30)
    })

    settings <- shiny::reactive({
      list(
        criteria = input$criteria,
        age = max(0, input$age %||% 2),
        days = max(0, input$days %||% 30),
        direction = input$direction %||% "either",
        logic = input$logic %||% "all",
        text = input$terms %||% "",
        preset = input$preset
      )
    })

    snapshot <- shiny::reactive({
      list(
        version = "similarity-1",
        index_id = index_id(),
        settings = settings()
      )
    })

    dismissal_key <- shiny::reactive({
      digest::digest(
        list(input$cohort, snapshot()),
        algo = "sha256"
      )
    })

    candidates <- shiny::reactive({
      shiny::req(records(), index_id())

      result <- workflow_similarity(records(), index_id(), settings())
      if (!nrow(result)) {
        return(result)
      }

      if (!isTRUE(input$include_excluded)) {
        result <- result[!result$excluded, , drop = FALSE]
      }

      dismissed <- state()$dismissals[[dismissal_key()]]
      if (is.null(dismissed)) {
        dismissed <- character()
      }

      result$dismissed <- result$record_id %in% dismissed

      cohort <- active()
      member_ids <- names(cohort$members)
      result$already_member <- result$record_id %in% member_ids

      if (!isTRUE(input$show_dismissed)) {
        result <- result[!result$dismissed, , drop = FALSE]
      }

      result
    })

    output$index_summary <- shiny::renderText({
      shiny::req(records())

      position <- match(index_id(), records()$record_id)
      if (!length(position) || is.na(position)) {
        return("Select an index record from the explorer.")
      }

      paste(
        "Index: Record",
        records()$record_number[position],
        "| Age:",
        workflow_value(records()$age_years[position]),
        "| Facility:",
        workflow_value(records()$facility[position])
      )
    })

    shiny::observeEvent(input$clear_index, index_id(NULL))

    button <- function(label, class, id) {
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

    callback <- function(event_map) {
      js <- vapply(
        names(event_map),
        function(class) {
          target <- jsonlite::toJSON(
            session$ns(event_map[[class]]),
            auto_unbox = TRUE
          )

          sprintf(
            "table.on('click', 'button.%s', function(){
              Shiny.setInputValue(%s, $(this).attr('data-id'), {priority:'event'});
            });",
            class,
            target
          )
        },
        character(1)
      )

      DT::JS(paste(js, collapse = "\n"))
    }

    output$candidate_count <- shiny::renderText({
      if (is.null(index_id())) {
        return("No index selected.")
      }
      paste(nrow(candidates()), "candidate records")
    })

    output$candidates <- DT::renderDT(
      {
        shiny::req(index_id())
        data <- candidates()

        if (!nrow(data)) {
          return(DT::datatable(
            data.frame(Message = "No candidates match these settings."),
            rownames = FALSE,
            selection = "none"
          ))
        }

        display <- data.frame(
          Record = data$record_number,
          Age = data$age_years,
          Facility = data$facility,
          Matches = data$criteria_matched,
          match_reason = data$match_reason,
          Days = data$day_difference,
          Review = vapply(
            data$record_id,
            function(id) button("Details", "candidate-details", id),
            character(1)
          ),
          Add = vapply(
            seq_len(nrow(data)),
            function(i) {
              if (data$already_member[i]) {
                "Included"
              } else {
                button("+", "btn-success candidate-add", data$record_id[i])
              }
            },
            character(1)
          ),
          Dismiss = vapply(
            seq_len(nrow(data)),
            function(i) {
              button(
                if (data$dismissed[i]) "Restore" else "Dismiss",
                "candidate-dismiss",
                data$record_id[i]
              )
            },
            character(1)
          )
        )

        DT::datatable(
          display,
          rownames = FALSE,
          escape = 1:6,
          selection = "none",
          callback = callback(c(
            "candidate-details" = "details",
            "candidate-add" = "add",
            "candidate-dismiss" = "dismiss"
          )),
          options = list(pageLength = 8, scrollX = TRUE, ordering = FALSE)
        )
      },
      server = TRUE
    )

    shiny::observeEvent(input$details, open_details(input$details))

    add_records <- function(data, reason, search_snapshot) {
      shiny::req(active())

      s <- state()
      cohort <- s$cohorts[[input$cohort]]

      for (i in seq_len(nrow(data))) {
        id <- data$record_id[[i]]
        if (!is.null(cohort$members[[id]])) {
          next
        }

        cohort$members[[id]] <- list(
          added_at = as.character(Sys.time()),
          reason = reason[[i]],
          notes = "",
          search_snapshot = search_snapshot,
          record_number_at_addition = data$record_number[[i]],
          event_date = as.character(data$event_date[[i]]),
          facility = workflow_value(data$facility[i])
        )
      }

      s$cohorts[[input$cohort]] <- cohort
      commit(s)
    }

    shiny::observeEvent(input$add, {
      data <- candidates()
      position <- match(input$add, data$record_id)
      shiny::req(!is.na(position), !data$already_member[position])

      add_records(
        data[position, , drop = FALSE],
        data$match_reason[position],
        snapshot()
      )
    })

    shiny::observeEvent(input$add_index, {
      shiny::req(active(), index_id())

      data <- records()
      position <- match(index_id(), data$record_id)
      shiny::req(!is.na(position))

      add_records(
        data[position, , drop = FALSE],
        "Explicitly added index encounter",
        snapshot()
      )
    })

    shiny::observeEvent(input$dismiss, {
      data <- candidates()
      shiny::req(input$dismiss %in% data$record_id)

      s <- state()
      key <- dismissal_key()
      previous <- s$dismissals[[key]]
      if (is.null(previous)) {
        previous <- character()
      }

      s$dismissals[[key]] <- if (input$dismiss %in% previous) {
        setdiff(previous, input$dismiss)
      } else {
        union(previous, input$dismiss)
      }

      commit(s)
    })

    shiny::observeEvent(input$bulk_add, {
      shiny::req(active(), index_id())

      data <- candidates()
      data <- data[!data$already_member & !data$dismissed, , drop = FALSE]
      shiny::req(nrow(data) > 0L)

      # Freeze the exact records and settings being confirmed.
      pending_bulk(list(
        cohort_id = input$cohort,
        data = data,
        snapshot = snapshot()
      ))

      shiny::showModal(shiny::modalDialog(
        title = "Confirm bulk addition",
        shiny::tags$p(
          paste("Add", nrow(data), "candidate records to", active()$name, "?")
        ),
        shiny::tags$p(
          "This adds all candidates in the workspace, not just the current table page."
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_bulk"), "Add records")
        )
      ))
    })

    shiny::observeEvent(input$confirm_bulk, {
      pending <- pending_bulk()
      shiny::req(pending, identical(input$cohort, pending$cohort_id))

      add_records(pending$data, pending$data$match_reason, pending$snapshot)
      pending_bulk(NULL)
      shiny::removeModal()
    })

    member_data <- shiny::reactive({
      cohort <- active()
      if (is.null(cohort) || !length(cohort$members)) {
        return(tibble::tibble())
      }

      ids <- names(cohort$members)
      data <- records()
      position <- match(ids, data$record_id)

      tibble::tibble(
        record_id = ids,
        record_number = data$record_number[position],
        available = !is.na(position),
        date = vapply(cohort$members, function(x) x$event_date, character(1)),
        reason = vapply(cohort$members, function(x) x$reason, character(1)),
        notes = vapply(cohort$members, function(x) x$notes, character(1))
      )
    })

    output$membership_count <- shiny::renderText({
      if (is.null(active())) {
        return("Create or select a cohort.")
      }

      data <- member_data()
      if (!nrow(data)) {
        return("No members.")
      }

      paste(
        nrow(data),
        "members;",
        sum(!data$available),
        "not found in the current import"
      )
    })

    output$members <- DT::renderDT(
      {
        data <- member_data()

        if (!nrow(data)) {
          return(DT::datatable(
            data.frame(Message = "No cohort members."),
            rownames = FALSE,
            selection = "none"
          ))
        }

        display <- data.frame(
          Record = data$record_number,
          Available = data$available,
          Date = data$date,
          Reason = data$reason,
          Notes = data$notes,
          Edit = vapply(
            data$record_id,
            function(id) button("Note", "member-note", id),
            character(1)
          ),
          Remove = vapply(
            data$record_id,
            function(id) button("Remove", "member-remove", id),
            character(1)
          )
        )

        DT::datatable(
          display,
          rownames = FALSE,
          escape = 1:5,
          selection = "none",
          callback = callback(c(
            "member-note" = "member_note",
            "member-remove" = "member_remove"
          )),
          options = list(pageLength = 8, scrollX = TRUE)
        )
      },
      server = TRUE
    )

    shiny::observeEvent(input$member_remove, {
      shiny::req(active())
      s <- state()
      s$cohorts[[input$cohort]]$members[[input$member_remove]] <- NULL
      commit(s)
    })

    editing_member <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$member_note, {
      member <- active()$members[[input$member_note]]
      shiny::req(member)
      editing_member(list(cohort = input$cohort, id = input$member_note))

      shiny::showModal(shiny::modalDialog(
        title = "Cohort membership note",
        shiny::textAreaInput(
          session$ns("member_text"),
          "Note",
          member$notes,
          rows = 4
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("save_member_note"), "Save")
        )
      ))
    })

    shiny::observeEvent(input$save_member_note, {
      target <- editing_member()
      shiny::req(target)

      s <- state()
      shiny::req(s$cohorts[[target$cohort]]$members[[target$id]])
      s$cohorts[[target$cohort]]$members[[target$id]]$notes <- input$member_text

      commit(s)
      shiny::removeModal()
    })

    shiny::observeEvent(input$save_notes, {
      shiny::req(active())
      s <- state()
      s$cohorts[[input$cohort]]$notes <- input$cohort_notes
      commit(s)
    })

    shiny::observeEvent(input$rename, {
      shiny::req(active())
      shiny::showModal(shiny::modalDialog(
        title = "Rename cohort",
        shiny::textInput(session$ns("rename_text"), "Name", active()$name),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_rename"), "Save")
        )
      ))
    })

    shiny::observeEvent(input$confirm_rename, {
      shiny::req(active(), nzchar(trimws(input$rename_text)))
      s <- state()
      s$cohorts[[input$cohort]]$name <- trimws(input$rename_text)
      commit(s)
      shiny::removeModal()
    })

    shiny::observeEvent(input$archive, {
      shiny::req(active())
      shiny::showModal(shiny::modalDialog(
        title = "Archive cohort?",
        "Membership and notes will be retained locally.",
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_archive"), "Archive")
        )
      ))
    })

    shiny::observeEvent(input$confirm_archive, {
      shiny::req(active())
      s <- state()
      s$cohorts[[input$cohort]]$archived <- TRUE
      commit(s)
      shiny::removeModal()
    })

    output$timeline <- shiny::renderPlot({
      data <- member_data()

      if (!nrow(data)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "Add cohort records to view a timeline.")
        return()
      }

      dates <- as.Date(data$date)
      usable <- !is.na(dates)

      if (!any(usable)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "No usable cohort encounter dates.")
        return()
      }

      graphics::plot(
        dates[usable],
        seq_len(sum(usable)),
        pch = 19,
        xlab = "Encounter date",
        ylab = "Cohort encounter",
        main = "Descriptive encounter timeline"
      )
    })

    output$export <- shiny::downloadHandler(
      filename = function() "investigation_cohort.csv",

      content = function(file) {
        shiny::req(active())

        members <- member_data()
        shiny::req(nrow(members))

        data <- records()
        position <- match(members$record_id, data$record_id)
        usable <- !is.na(position)

        output <- data[position[usable], , drop = FALSE]
        output$cohort_name <- active()$name
        output$inclusion_reason <- members$reason[usable]
        output$membership_notes <- members$notes[usable]
        output$exported_at <- as.character(Sys.time())

        readr::write_csv(workflow_csv_safe(output), file, na = "")
      }
    )
  })
}

`%||%` <- function(x, y) {
  if (is.null(x) || !length(x)) y else x
}
