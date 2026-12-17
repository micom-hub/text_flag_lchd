# R/mod_cohort_builder.R
#
# Requires workflow_helpers.R and cohort_graph_helpers.R.
#
# Multiple index records may belong to a cohort.
# One index is active for similarity exploration.
# Associations describe investigation workflow, not confirmed
# identity, social connection, or causation.


# ==================================================================
# UI
# ==================================================================

cohort_builder_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "investigation-workspace",

    bslib::card(
      class = "investigation-parameters",

      bslib::card_header(
        "Index case and similarity parameters"
      ),

      shiny::tags$div(
        class = "investigation-index-summary",
        shiny::textOutput(ns("index_summary"))
      ),

      shiny::selectInput(
        ns("active_index"),
        "Explore an index already in this cohort",
        choices = list("Select an index" = "")
      ),

      shiny::tags$p(
        class = "small text-muted",
        "Similarity identifies encounters for review. ",
        "It does not establish person identity or social connectedness."
      ),

      bslib::layout_columns(
        col_widths = c(4, 4, 4),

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

        shiny::selectInput(
          ns("logic"),
          "Criteria logic",
          choices = c(
            "All selected criteria" = "all",
            "Any selected criterion" = "any"
          )
        ),

        shiny::selectInput(
          ns("direction"),
          "Date direction",
          choices = c(
            "Either side of index" = "either",
            "Before index" = "before",
            "After index" = "after"
          )
        )
      ),

      shiny::checkboxGroupInput(
        ns("criteria"),
        "Similarity criteria",
        choices = c(
          "Age" = "age",
          "Encounter date" = "date",
          "Facility" = "facility",
          "Assigned/home ZIP" = "zip",
          "Shared ICD-10 code" = "icd",
          "Text terms" = "text"
        ),
        selected = c("age", "date"),
        inline = TRUE
      ),

      bslib::layout_columns(
        col_widths = c(3, 3, 6),

        shiny::numericInput(
          ns("age"),
          "Age tolerance — years",
          value = 2,
          min = 0
        ),

        shiny::numericInput(
          ns("days"),
          "Date tolerance — days",
          value = 30,
          min = 0
        ),

        shiny::textInput(
          ns("terms"),
          "Literal text terms",
          placeholder = "Separate alternatives with semicolons"
        )
      ),

      shiny::tags$div(
        class = "investigation-parameter-footer",

        shiny::tags$div(
          shiny::checkboxInput(
            ns("show_dismissed"),
            "Show dismissed candidates",
            FALSE
          ),

          shiny::checkboxInput(
            ns("include_excluded"),
            "Include surveillance-excluded records",
            FALSE
          )
        ),

        shiny::tags$div(
          class = "investigation-index-actions",

          shiny::actionButton(
            ns("clear_index"),
            "Clear index",
            class = "btn-outline-secondary"
          )
        )
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),

      bslib::card(
        class = "investigation-panel investigation-candidates-panel",

        bslib::card_header(
          shiny::tags$div(
            class = "investigation-panel-heading",
            shiny::tags$strong("Similar encounters"),
            shiny::textOutput(ns("candidate_count"))
          )
        ),

        shiny::tags$p(
          class = "small text-muted",
          "Check a record to associate it with the active index, ",
          "or drag its six-dot grip into the cohort. ",
          "A record can be associated with more than one index."
        ),

        shiny::tags$div(
          class = "investigation-table-region",
          DT::DTOutput(ns("candidates"))
        ),

        shiny::actionButton(
          ns("bulk_add"),
          "Review bulk addition",
          class = "btn-outline-primary"
        ),

        shiny::tags$p(
          class = "small text-muted",
          "Bulk addition includes all eligible workspace candidates, ",
          "not just the current table page."
        )
      ),

      bslib::card(
        class = "investigation-panel investigation-cohort-panel",

        bslib::card_header("Investigation cohort"),

        bslib::layout_columns(
          col_widths = c(8, 4),

          shiny::selectInput(
            ns("cohort"),
            "Active cohort",
            choices = list("Create or select a cohort" = "")
          ),

          shiny::tags$div(
            class = "investigation-create-cohort",

            shiny::actionButton(
              ns("new_cohort"),
              "New cohort",
              class = "btn-primary"
            )
          )
        ),

        shiny::textOutput(ns("membership_count")),

        shiny::tags$div(
          id = ns("cohort_drop_zone"),
          class = "cohort-drop-zone",
          role = "region",
          `aria-label` = "Investigation cohort drop area",

          shiny::tags$div(
            class = "cohort-drop-instruction",
            "Drop a candidate here to associate it with the active index"
          ),

          shiny::tags$div(
            class = "investigation-table-region",
            DT::DTOutput(ns("members"))
          )
        ),

        shiny::tags$details(
          class = "investigation-cohort-options",

          shiny::tags$summary("Cohort notes and management"),

          shiny::textAreaInput(
            ns("cohort_notes"),
            "Cohort notes",
            rows = 3
          ),

          shiny::tags$div(
            class = "investigation-cohort-actions",

            shiny::actionButton(ns("save_notes"), "Save notes"),
            shiny::actionButton(ns("rename"), "Rename"),
            shiny::actionButton(ns("archive"), "Archive")
          )
        ),

        shiny::tags$details(
          class = "investigation-timeline",

          shiny::tags$summary("Cohort timeline"),

          plotly::plotlyOutput(
            ns("timeline"),
            height = "450px"
          ),

          shiny::textOutput(ns("timeline_note")),

          shiny::tags$p(
            class = "small text-muted",
            "Dates determine horizontal position. ",
            "Connections show which index exploration added a record, ",
            "not identity, social connection, or causation. ",
            "Hover for a summary; click a node for full details."
          )
        ),

        shiny::downloadButton(
          ns("export"),
          "Download cohort CSV"
        )
      )
    )
  )
}


# ==================================================================
# SERVER
# ==================================================================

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
    editing_member <- shiny::reactiveVal(NULL)
    management_target <- shiny::reactiveVal(NULL)
    preferred_cohort <- shiny::reactiveVal(NULL)

    timeline_source <- session$ns("timeline")

    
# --------------------------------------------------------------
    # General helpers
    # --------------------------------------------------------------

    valid_id <- function(record_id, data) {
      is.character(record_id) &&
        length(record_id) == 1L &&
        !is.na(record_id) &&
        nzchar(record_id) &&
        record_id %in% data$record_id
    }

    valid_scalar_text <- function(value) {
      is.character(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        nzchar(value)
    }

    numeric_setting <- function(value, default) {
      if (
        !is.numeric(value) ||
          length(value) != 1L ||
          is.na(value) ||
          !is.finite(value)
      ) {
        return(default)
      }

      max(0, value)
    }

    escape_attribute <- function(value) {
      as.character(
        htmltools::htmlEscape(value, attribute = TRUE)
      )
    }

    button <- function(label, class, record_id) {
      paste0(
        '<button type="button" class="btn btn-sm ',
        class,
        '" data-id="',
        escape_attribute(record_id),
        '">',
        as.character(htmltools::htmlEscape(label)),
        "</button>"
      )
    }

    callback <- function(event_map) {
      javascript <- vapply(
        names(event_map),
        function(class) {
          target <- jsonlite::toJSON(
            session$ns(event_map[[class]]),
            auto_unbox = TRUE
          )

          sprintf(
            "table.on('click', 'button.%s', function() {
              Shiny.setInputValue(
                %s,
                $(this).attr('data-id'),
                {priority: 'event'}
              );
            });",
            class,
            target
          )
        },
        character(1)
      )

      DT::JS(paste(javascript, collapse = "\n"))
    }

    empty_table <- function(message) {
      DT::datatable(
        data.frame(Message = message),
        rownames = FALSE,
        escape = TRUE,
        selection = "none",
        options = list(
          dom = "t",
          ordering = FALSE
        )
      )
    }

    
# --------------------------------------------------------------
    # Active cohort
    # --------------------------------------------------------------

    active <- shiny::reactive({
      cohort_id <- input$cohort

      if (!valid_scalar_text(cohort_id)) {
        return(NULL)
      }

      cohort <- state()$cohorts[[cohort_id]]

      if (is.null(cohort) || isTRUE(cohort$archived)) {
        return(NULL)
      }

      cohort_upgrade(cohort)
    })

    shiny::observe({
      cohorts <- state()$cohorts
      ids <- names(cohorts)

      if (is.null(ids)) {
        ids <- character()
      }

      if (length(ids) > 0L) {
        ids <- ids[
          !vapply(
            cohorts[ids],
            function(cohort) isTRUE(cohort$archived),
            logical(1)
          )
        ]
      }

      choices <- list("Create or select a cohort" = "")

      if (length(ids) > 0L) {
        labels <- vapply(
          cohorts[ids],
          function(cohort) {
            as.character(cohort$name %||% "Unnamed cohort")
          },
          character(1)
        )

        choices <- c(
          choices,
          stats::setNames(as.list(ids), labels)
        )
      }

      preferred <- preferred_cohort()
      selected <- shiny::isolate(input$cohort)

      if (
        valid_scalar_text(preferred) &&
          preferred %in% ids
      ) {
        selected <- preferred
      } else if (
        !valid_scalar_text(selected) ||
          !selected %in% ids
      ) {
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
      if (identical(input$cohort, preferred_cohort())) {
        preferred_cohort(NULL)
      }

      pending_bulk(NULL)

      cohort <- active()

      shiny::updateTextAreaInput(
        session,
        "cohort_notes",
        value = if (is.null(cohort)) {
          ""
        } else {
          cohort$notes %||% ""
        }
      )
    })

    
# --------------------------------------------------------------
    # Create cohort
    # --------------------------------------------------------------

    shiny::observeEvent(input$new_cohort, {
      shiny::showModal(
        shiny::modalDialog(
          title = "Create investigation cohort",

          shiny::textInput(
            session$ns("new_name"),
            "Name"
          ),

          footer = shiny::tagList(
            shiny::modalButton("Cancel"),

            shiny::actionButton(
              session$ns("confirm_new"),
              "Create"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$confirm_new, {
      name <- trimws(input$new_name %||% "")
      shiny::req(valid_scalar_text(name))

      cohort_id <- paste0(
        "cohort_",
        digest::digest(
          list(Sys.time(), runif(1)),
          algo = "sha256"
        )
      )

      s <- state()

      s$cohorts[[cohort_id]] <- list(
        name = name,
        notes = "",
        archived = FALSE,
        created_at = as.character(Sys.time()),
        members = list()
      )

      commit(s)
      preferred_cohort(cohort_id)
      shiny::removeModal()
    })

    
# --------------------------------------------------------------
    # Index promotion
    # --------------------------------------------------------------

    ensure_index <- function(cohort, record_id, data) {
      if (!valid_id(record_id, data)) {
        return(cohort)
      }

      position <- match(record_id, data$record_id)
      record <- data[position, , drop = FALSE]

      member <- cohort$members[[record_id]]

      if (is.null(member)) {
        member <- cohort_new_member(
          record,
          reason = "Selected by reviewer as an index encounter"
        )
      }

      member <- cohort_member_upgrade(member)

      if (!isTRUE(member$is_index)) {
        member$is_index <- TRUE
        member$index_added_at <- as.character(Sys.time())
      }

      cohort$members[[record_id]] <- member
      cohort
    }

    shiny::observe({
      cohort <- active()
      current_index <- index_id()
      data <- records()

      if (
        is.null(cohort) ||
          !valid_id(current_index, data)
      ) {
        return()
      }

      member <- cohort$members[[current_index]]

      if (
        !is.null(member) &&
          isTRUE(member$is_index)
      ) {
        return()
      }

      s <- state()

      s$cohorts[[input$cohort]] <- ensure_index(
        cohort,
        current_index,
        data
      )

      commit(s)
    })

    # Empty-safe index choices. No labels are constructed for zero IDs.
    shiny::observe({
      cohort <- active()
      data <- records()
      ids <- cohort_index_ids(cohort)

      positions <- match(ids, data$record_id)
      available <- !is.na(positions)

      ids <- ids[available]
      positions <- positions[available]

      choices <- list("Select an index" = "")

      if (length(ids) > 0L) {
        labels <- vapply(
          positions,
          function(position) {
            paste(
              "Record",
              data$record_number[[position]]
            )
          },
          character(1)
        )

        choices <- c(
          choices,
          stats::setNames(as.list(ids), labels)
        )
      }

      selected <- index_id()

      if (
        !valid_scalar_text(selected) ||
          !selected %in% ids
      ) {
        selected <- ""
      }

      shiny::updateSelectInput(
        session,
        "active_index",
        choices = choices,
        selected = selected
      )
    })

    shiny::observeEvent(input$active_index, {
      selected <- input$active_index

      if (
        valid_id(selected, records()) &&
          selected %in% cohort_index_ids(active()) &&
          !identical(selected, index_id())
      ) {
        index_id(selected)
      }
    })

    shiny::observeEvent(input$clear_index, {
      index_id(NULL)
      pending_bulk(NULL)
    })

    output$index_summary <- shiny::renderText({
      data <- records()
      selected <- index_id()

      if (!valid_id(selected, data)) {
        return("Select an index record from the explorer.")
      }

      position <- match(selected, data$record_id)

      paste(
        "Index: Record",
        data$record_number[position],
        "| Age:",
        workflow_value(data$age_years[position]),
        "| Facility:",
        workflow_value(data$facility[position])
      )
    })

    
# --------------------------------------------------------------
    # Similarity parameters
    # --------------------------------------------------------------

    shiny::observeEvent(input$preset, {
      if (
        is.null(input$preset) ||
          input$preset == "custom"
      ) {
        return()
      }

      criteria <- switch(
        input$preset,
        nearby = c("age", "date"),
        location = c("facility", "zip"),
        diagnosis = c("icd", "date"),
        c("age", "date")
      )

      shiny::updateCheckboxGroupInput(
        session,
        "criteria",
        selected = criteria
      )

      shiny::updateSelectInput(
        session,
        "logic",
        selected = "all"
      )

      shiny::updateNumericInput(session, "age", value = 2)
      shiny::updateNumericInput(session, "days", value = 30)
    })

    settings <- shiny::reactive({
      list(
        criteria = intersect(
          input$criteria %||% character(),
          c("age", "date", "facility", "zip", "icd", "text")
        ),
        age = numeric_setting(input$age, 2),
        days = numeric_setting(input$days, 30),
        direction = input$direction %||% "either",
        logic = input$logic %||% "all",
        text = input$terms %||% "",
        preset = input$preset %||% "custom"
      )
    })

    snapshot <- shiny::reactive({
      list(
        version = "similarity-1",
        index_id = index_id(),
        settings = settings(),
        include_excluded = isTRUE(input$include_excluded)
      )
    })

    dismissal_key <- shiny::reactive({
      digest::digest(
        list(input$cohort, snapshot()),
        algo = "sha256"
      )
    })

    
# --------------------------------------------------------------
    # Candidate records
    # --------------------------------------------------------------

    candidates <- shiny::reactive({
      data <- records()
      selected <- index_id()

      if (!valid_id(selected, data)) {
        return(tibble::tibble())
      }

      result <- workflow_similarity(
        data,
        selected,
        settings()
      )

      if (!nrow(result)) {
        return(result)
      }

      if (!isTRUE(input$include_excluded)) {
        result <- result[
          !(result$excluded %in% TRUE),
          ,
          drop = FALSE
        ]
      }

      dismissed <- state()$dismissals[[dismissal_key()]]
      if (is.null(dismissed)) {
        dismissed <- character()
      }

      result$dismissed <- result$record_id %in% dismissed

      cohort <- active()
      member_ids <- if (is.null(cohort)) {
        character()
      } else {
        names(cohort$members)
      }

      result$in_cohort <- result$record_id %in% member_ids

      result$already_member <- vapply(
        result$record_id,
        function(record_id) {
          if (is.null(cohort)) {
            return(FALSE)
          }

          member <- cohort$members[[record_id]]

          !is.null(member) &&
            selected %in% cohort_parent_ids(member)
        },
        logical(1)
      )

      if (!isTRUE(input$show_dismissed)) {
        result <- result[
          !result$dismissed,
          ,
          drop = FALSE
        ]
      }

      result
    })

    output$candidate_count <- shiny::renderText({
      if (!valid_id(index_id(), records())) {
        return("No index selected.")
      }

      paste(nrow(candidates()), "candidate records")
    })

    output$candidates <- DT::renderDT(
      {
        data <- candidates()

        if (!valid_id(index_id(), records())) {
          return(
            empty_table(
              "Select an index record to explore candidates."
            )
          )
        }

        if (!nrow(data)) {
          return(
            empty_table(
              "No candidates match the current settings."
            )
          )
        }

        grip_html <- vapply(
          seq_len(nrow(data)),
          function(i) {
            if (data$already_member[[i]]) {
              return("")
            }

            dots <- paste(
              rep(
                '<span class="cohort-grip-dot"></span>',
                6L
              ),
              collapse = ""
            )

            paste0(
              '<span class="cohort-drag-grip" draggable="true" ',
              'data-id="',
              escape_attribute(data$record_id[[i]]),
              '" role="img" aria-label="Drag record ',
              data$record_number[[i]],
              ' to cohort" title="Drag to the investigation cohort">',
              dots,
              "</span>"
            )
          },
          character(1)
        )

        checkbox_html <- vapply(
          seq_len(nrow(data)),
          function(i) {
            number <- data$record_number[[i]]

            if (data$already_member[[i]]) {
              return(
                paste0(
                  '<input type="checkbox" class="cohort-add-checkbox" ',
                  'checked disabled aria-label="Record ',
                  number,
                  ' already associated with this index">'
                )
              )
            }

            paste0(
              '<input type="checkbox" class="cohort-add-checkbox" ',
              'data-id="',
              escape_attribute(data$record_id[[i]]),
              '" aria-label="Associate record ',
              number,
              ' with the current index">'
            )
          },
          character(1)
        )

        display <- data.frame(
          Grip = grip_html,
          Add = checkbox_html,
          Record = data$record_number,
          Age = data$age_years,
          Facility = data$facility,
          Matches = data$criteria_matched,
          Reason = data$match_reason,
          Days = data$day_difference,

          Details = vapply(
            data$record_id,
            function(record_id) {
              button(
                "Details",
                "record-detail-button candidate-details",
                record_id
              )
            },
            character(1)
          ),

          Dismiss = vapply(
            seq_len(nrow(data)),
            function(i) {
              button(
                if (data$dismissed[[i]]) "Restore" else "Dismiss",
                "candidate-dismiss",
                data$record_id[[i]]
              )
            },
            character(1)
          ),

          check.names = FALSE
        )

        add_input <- jsonlite::toJSON(
          session$ns("add"),
          auto_unbox = TRUE
        )

        details_input <- jsonlite::toJSON(
          session$ns("details"),
          auto_unbox = TRUE
        )

        dismiss_input <- jsonlite::toJSON(
          session$ns("dismiss"),
          auto_unbox = TRUE
        )

        drop_zone_id <- jsonlite::toJSON(
          session$ns("cohort_drop_zone"),
          auto_unbox = TRUE
        )

        callback_js <- DT::JS(
          sprintf(
            "
          table.on(
            'change.cohortAdd',
            'input.cohort-add-checkbox',
            function() {
              if (!this.checked || this.disabled) return;
              Shiny.setInputValue(
                %s,
                $(this).attr('data-id'),
                {priority: 'event'}
              );
            }
          );

          table.on(
            'click.cohortDetails',
            'button.candidate-details',
            function() {
              Shiny.setInputValue(
                %s,
                $(this).attr('data-id'),
                {priority: 'event'}
              );
            }
          );

          table.on(
            'click.cohortDismiss',
            'button.candidate-dismiss',
            function() {
              Shiny.setInputValue(
                %s,
                $(this).attr('data-id'),
                {priority: 'event'}
              );
            }
          );

          table.on(
            'dragstart.cohortDrag',
            '.cohort-drag-grip',
            function(event) {
              var transfer = event.originalEvent.dataTransfer;
              var id = $(this).attr('data-id');

              transfer.setData('application/x-mi-cohort-record', id);
              transfer.setData('text/plain', id);
              transfer.effectAllowed = 'copy';

              $(this).closest('tr').addClass('cohort-dragging');
            }
          );

          table.on(
            'dragend.cohortDrag',
            '.cohort-drag-grip',
            function() {
              $(this).closest('tr').removeClass('cohort-dragging');
              $('.cohort-drop-zone').removeClass('cohort-drop-active');
            }
          );

          var zone = document.getElementById(%s);

          if (zone) {
            var $zone = $(zone);
            $zone.off('.cohortDrop');

            $zone.on('dragover.cohortDrop', function(event) {
              var transfer = event.originalEvent.dataTransfer;
              var types = Array.from(transfer.types || []);

              if (types.indexOf('application/x-mi-cohort-record') < 0) return;

              event.preventDefault();
              transfer.dropEffect = 'copy';
              $zone.addClass('cohort-drop-active');
            });

            $zone.on('dragleave.cohortDrop', function(event) {
              var next = event.originalEvent.relatedTarget;

              if (!next || !zone.contains(next)) {
                $zone.removeClass('cohort-drop-active');
              }
            });

            $zone.on('drop.cohortDrop', function(event) {
              var transfer = event.originalEvent.dataTransfer;
              var id = transfer.getData('application/x-mi-cohort-record');

              if (!id) return;

              event.preventDefault();
              $zone.removeClass('cohort-drop-active');

              Shiny.setInputValue(
                %s,
                id,
                {priority: 'event'}
              );
            });
          }
          ",
            add_input,
            details_input,
            dismiss_input,
            drop_zone_id,
            add_input
          )
        )

        DT::datatable(
          display,
          rownames = FALSE,
          escape = 3:8,
          selection = "none",
          callback = callback_js,

          options = list(
            pageLength = 8,
            lengthMenu = c(8, 15, 25),
            scrollX = TRUE,
            ordering = FALSE,

            columnDefs = list(
              list(
                targets = 0,
                className = "cohort-grip-cell",
                width = "24px"
              ),
              list(
                targets = c(1, 8, 9),
                className = "workflow-action-cell"
              ),
              list(
                targets = 6,
                className = "cohort-match-reason"
              )
            )
          )
        )
      },
      server = TRUE
    )

    shiny::observeEvent(input$details, {
      if (valid_id(input$details, records())) {
        open_details(input$details)
      }
    })

    
# --------------------------------------------------------------
    # Add associations
    # --------------------------------------------------------------

    add_records <- function(data, reason, search_snapshot) {
      cohort <- active()
      shiny::req(cohort)

      parent <- search_snapshot$index_id
      current_data <- records()

      shiny::req(
        valid_id(parent, current_data),
        nrow(data) > 0L,
        length(reason) == nrow(data),
        all(data$record_id %in% current_data$record_id)
      )

      cohort <- ensure_index(
        cohort,
        parent,
        current_data
      )

      skipped <- character()
      additions <- 0L

      for (i in seq_len(nrow(data))) {
        child <- data$record_id[[i]]
        if (identical(parent, child)) {
          next
        }

        member <- cohort$members[[child]]

        if (is.null(member)) {
          member <- cohort_new_member(
            data[i, , drop = FALSE],
            reason = reason[[i]]
          )
        }

        member <- cohort_member_upgrade(member)

        if (cohort_would_cycle(cohort, parent, child)) {
          skipped <- c(skipped, child)
          next
        }

        key <- digest::digest(
          list(parent, search_snapshot),
          algo = "sha256"
        )

        if (!is.null(member$associations[[key]])) {
          next
        }

        member$associations[[key]] <- list(
          index_record_id = parent,
          match_reason = reason[[i]],
          search_snapshot = search_snapshot,
          added_at = as.character(Sys.time())
        )

        cohort$members[[child]] <- member
        additions <- additions + 1L
      }

      if (additions > 0L) {
        s <- state()
        s$cohorts[[input$cohort]] <- cohort
        commit(s)
      }

      if (length(skipped)) {
        shiny::showNotification(
          paste(
            length(skipped),
            "association(s) were not added because they would create a circular hierarchy."
          ),
          type = "warning"
        )
      }

      invisible(additions)
    }

    shiny::observeEvent(input$add, {
      if (is.null(active())) {
        shiny::showNotification(
          "Create or select a cohort before adding records.",
          type = "warning"
        )
        return()
      }

      data <- candidates()
      position <- match(input$add, data$record_id)

      shiny::req(
        length(position) == 1L,
        !is.na(position),
        !data$already_member[position]
      )

      add_records(
        data[position, , drop = FALSE],
        data$match_reason[position],
        snapshot()
      )
    })

    
# --------------------------------------------------------------
    # Candidate dismissal
    # --------------------------------------------------------------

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

    
# --------------------------------------------------------------
    # Bulk addition
    # --------------------------------------------------------------

    shiny::observeEvent(input$bulk_add, {
      shiny::req(
        active(),
        valid_id(index_id(), records())
      )

      data <- candidates()

      if (nrow(data)) {
        data <- data[
          !data$already_member & !data$dismissed,
          ,
          drop = FALSE
        ]
      }

      if (!nrow(data)) {
        shiny::showNotification(
          "There are no new candidate associations to add.",
          type = "message"
        )
        return()
      }

      pending_bulk(list(
        cohort_id = input$cohort,
        data = data,
        snapshot = snapshot()
      ))

      shiny::showModal(
        shiny::modalDialog(
          title = "Confirm bulk addition",

          shiny::tags$p(
            paste(
              "Associate",
              nrow(data),
              "candidate records with the selected index in",
              active()$name,
              "?"
            )
          ),

          shiny::tags$p(
            "This includes workspace candidates, not just the current table page."
          ),

          footer = shiny::tagList(
            shiny::modalButton("Cancel"),

            shiny::actionButton(
              session$ns("confirm_bulk"),
              "Add records"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$confirm_bulk, {
      pending <- pending_bulk()

      shiny::req(
        pending,
        active(),
        identical(input$cohort, pending$cohort_id)
      )

      current_ids <- records()$record_id

      if (
        !pending$snapshot$index_id %in% current_ids ||
          !all(pending$data$record_id %in% current_ids)
      ) {
        pending_bulk(NULL)
        shiny::removeModal()

        shiny::showNotification(
          "The imported dataset changed. Review the candidates again.",
          type = "warning"
        )

        return()
      }

      add_records(
        pending$data,
        pending$data$match_reason,
        pending$snapshot
      )

      pending_bulk(NULL)
      shiny::removeModal()
    })

    
# --------------------------------------------------------------
    # Membership data
    # --------------------------------------------------------------

    member_data <- shiny::reactive({
      cohort <- active()

      if (is.null(cohort) || !length(cohort$members)) {
        return(tibble::tibble())
      }

      ids <- names(cohort$members)
      data <- records()
      positions <- match(ids, data$record_id)

      number_for <- function(record_id) {
        current <- match(record_id, data$record_id)

        if (!is.na(current)) {
          return(as.character(data$record_number[current]))
        }

        member <- cohort$members[[record_id]]

        if (is.null(member)) {
          return("Unknown saved record")
        }

        paste0(
          member$record_number_at_addition %||% "?",
          " (not in import)"
        )
      }

      tibble::tibble(
        record_id = ids,

        record_number = vapply(
          ids,
          number_for,
          character(1)
        ),

        available = !is.na(positions),

        is_index = vapply(
          cohort$members,
          function(member) isTRUE(member$is_index),
          logical(1)
        ),

        date = vapply(
          seq_along(ids),
          function(i) {
            if (!is.na(positions[i])) {
              as.character(data$event_date[positions[i]])
            } else {
              as.character(
                cohort$members[[ids[i]]]$event_date %||%
                  NA_character_
              )
            }
          },
          character(1)
        ),

        associated_indexes = vapply(
          cohort$members,
          function(member) {
            parents <- cohort_parent_ids(member)
            if (!length(parents)) {
              return("—")
            }

            paste(
              vapply(parents, number_for, character(1)),
              collapse = ", "
            )
          },
          character(1)
        ),

        reason = vapply(
          cohort$members,
          cohort_member_reasons,
          character(1)
        ),

        notes = vapply(
          cohort$members,
          function(member) member$notes %||% "",
          character(1)
        )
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
        sum(data$is_index),
        "indexes;",
        sum(!data$available),
        "not found in the current import"
      )
    })

    
# --------------------------------------------------------------
    # Membership table
    # --------------------------------------------------------------

    output$members <- DT::renderDT(
      {
        data <- member_data()

        if (!nrow(data)) {
          return(empty_table("No cohort members."))
        }

        display <- data.frame(
          Record = data$record_number,
          Role = ifelse(data$is_index, "Index", "Similar encounter"),
          Available = data$available,
          Date = data$date,
          `Associated indexes` = data$associated_indexes,
          Reason = data$reason,
          Notes = data$notes,

          Explore = vapply(
            seq_len(nrow(data)),
            function(i) {
              if (!data$available[i]) {
                return("Not in import")
              }

              button(
                if (data$is_index[i]) "Explore index" else "Make index",
                "member-index",
                data$record_id[i]
              )
            },
            character(1)
          ),

          Edit = vapply(
            data$record_id,
            function(record_id) {
              button("Note", "member-note", record_id)
            },
            character(1)
          ),

          Remove = vapply(
            data$record_id,
            function(record_id) {
              button("Remove", "member-remove", record_id)
            },
            character(1)
          ),

          check.names = FALSE
        )

        table <- DT::datatable(
          display,
          rownames = FALSE,
          escape = 1:7,
          selection = "none",

          callback = callback(c(
            "member-index" = "member_index",
            "member-note" = "member_note",
            "member-remove" = "member_remove"
          )),

          options = list(
            pageLength = 8,
            scrollX = TRUE,
            ordering = FALSE,

            columnDefs = list(
              list(
                targets = 7:9,
                className = "workflow-action-cell"
              )
            )
          )
        )

        DT::formatStyle(
          table,
          "Role",
          target = "row",

          backgroundColor = DT::styleEqual(
            c("Index", "Similar encounter"),
            c(
              "rgba(190, 45, 45, 0.12)",
              "rgba(35, 105, 190, 0.10)"
            )
          )
        )
      },
      server = TRUE
    )

    shiny::observeEvent(input$member_index, {
      cohort <- active()
      selected <- input$member_index

      shiny::req(
        cohort,
        selected %in% names(cohort$members),
        valid_id(selected, records())
      )

      index_id(selected)
    })

    shiny::observeEvent(input$member_remove, {
      cohort <- active()
      selected <- input$member_remove

      shiny::req(
        cohort,
        selected %in% names(cohort$members)
      )

      edges <- cohort_edges(cohort)

      if (selected %in% edges$from) {
        shiny::showNotification(
          paste(
            "This record has dependent associations.",
            "Remove its associated child records first."
          ),
          type = "warning"
        )
        return()
      }

      if (identical(index_id(), selected)) {
        index_id(NULL)
      }

      s <- state()
      cohort$members[[selected]] <- NULL
      s$cohorts[[input$cohort]] <- cohort

      commit(s)
    })

    
# --------------------------------------------------------------
    # Membership notes
    # --------------------------------------------------------------

    shiny::observeEvent(input$member_note, {
      cohort <- active()
      shiny::req(cohort)

      member <- cohort$members[[input$member_note]]
      shiny::req(member)

      editing_member(list(
        cohort = input$cohort,
        id = input$member_note
      ))

      shiny::showModal(
        shiny::modalDialog(
          title = "Cohort membership note",

          shiny::textAreaInput(
            session$ns("member_text"),
            "Note",
            value = member$notes %||% "",
            rows = 4
          ),

          footer = shiny::tagList(
            shiny::modalButton("Cancel"),

            shiny::actionButton(
              session$ns("save_member_note"),
              "Save"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$save_member_note, {
      target <- editing_member()
      shiny::req(target)

      s <- state()

      shiny::req(
        s$cohorts[[target$cohort]]$members[[target$id]]
      )

      s$cohorts[[target$cohort]]$members[[target$id]]$notes <-
        input$member_text %||% ""

      commit(s)
      editing_member(NULL)
      shiny::removeModal()
    })

    
# --------------------------------------------------------------
    # Cohort management
    # --------------------------------------------------------------

    shiny::observeEvent(input$save_notes, {
      shiny::req(active())

      s <- state()

      s$cohorts[[input$cohort]]$notes <-
        input$cohort_notes %||% ""

      commit(s)

      shiny::showNotification(
        "Cohort notes saved.",
        type = "message"
      )
    })

    shiny::observeEvent(input$rename, {
      cohort <- active()
      shiny::req(cohort)

      management_target(input$cohort)

      shiny::showModal(
        shiny::modalDialog(
          title = "Rename cohort",

          shiny::textInput(
            session$ns("rename_text"),
            "Name",
            value = cohort$name
          ),

          footer = shiny::tagList(
            shiny::modalButton("Cancel"),

            shiny::actionButton(
              session$ns("confirm_rename"),
              "Save"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$confirm_rename, {
      target <- management_target()
      name <- trimws(input$rename_text %||% "")

      shiny::req(target, valid_scalar_text(name))

      s <- state()
      shiny::req(s$cohorts[[target]])

      s$cohorts[[target]]$name <- name

      commit(s)
      management_target(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$archive, {
      shiny::req(active())
      management_target(input$cohort)

      shiny::showModal(
        shiny::modalDialog(
          title = "Archive cohort?",
          "Membership and notes will be retained locally.",

          footer = shiny::tagList(
            shiny::modalButton("Cancel"),

            shiny::actionButton(
              session$ns("confirm_archive"),
              "Archive"
            )
          )
        )
      )
    })

    shiny::observeEvent(input$confirm_archive, {
      target <- management_target()
      shiny::req(target)

      s <- state()
      shiny::req(s$cohorts[[target]])

      s$cohorts[[target]]$archived <- TRUE

      index_id(NULL)
      pending_bulk(NULL)

      commit(s)
      management_target(NULL)
      shiny::removeModal()
    })

    
# --------------------------------------------------------------
    # Timeline graph
    # --------------------------------------------------------------

    timeline_data <- shiny::reactive({
      cohort_graph_data(
        active(),
        records()
      )
    })

    output$timeline_note <- shiny::renderText({
      graph <- timeline_data()

      if (is.null(graph)) {
        return("No cohort records.")
      }

      paste(
        sum(is.na(graph$nodes$date)),
        "record(s) without dates are omitted from the dated graph;",
        sum(!graph$nodes$available),
        "record(s) are not in the current import."
      )
    })

    finalize_timeline <- function(figure) {
      figure <- plotly::config(
        figure,
        displaylogo = FALSE
      )

      # Send node clicks directly to Shiny.
      # No event_data() observer is needed during widget initialization.
      click_input <- jsonlite::toJSON(
        session$ns("timeline_node"),
        auto_unbox = TRUE
      )

      htmlwidgets::onRender(
        figure,
        sprintf(
          "
          function(el, x) {
            if (el.__miCohortClickHandler &&
                typeof el.removeListener === 'function') {
              el.removeListener(
                'plotly_click',
                el.__miCohortClickHandler
              );
            }

            el.__miCohortClickHandler = function(event) {
              if (!event || !event.points) return;

              var point = event.points.find(function(p) {
                return typeof p.customdata === 'string' &&
                       p.customdata.length > 0;
              });

              if (!point) return;

              Shiny.setInputValue(
                %s,
                point.customdata,
                {priority: 'event'}
              );
            };

            el.on(
              'plotly_click',
              el.__miCohortClickHandler
            );
          }
          ",
          click_input
        )
      )
    }

    empty_timeline <- function(message) {
      figure <- plotly::plot_ly(
        source = timeline_source
      )

      figure <- plotly::layout(
        figure,

        annotations = list(list(
          text = message,
          x = 0.5,
          y = 0.5,
          xref = "paper",
          yref = "paper",
          showarrow = FALSE
        )),

        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE)
      )

      finalize_timeline(figure)
    }

    output$timeline <- plotly::renderPlotly({
      graph <- timeline_data()

      if (is.null(graph)) {
        return(
          empty_timeline(
            "Add cohort records to view the graph."
          )
        )
      }

      nodes <- graph$nodes
      dated <- nodes[
        !is.na(nodes$date),
        ,
        drop = FALSE
      ]

      if (!nrow(dated)) {
        return(
          empty_timeline(
            "No usable encounter dates."
          )
        )
      }

      edges <- graph$edges |>
        dplyr::filter(
          .data$from %in% dated$record_id,
          .data$to %in% dated$record_id
        )

      figure <- plotly::plot_ly(
        source = timeline_source
      )

      annotations <- list()

      date_milliseconds <- function(date) {
        as.numeric(
          as.POSIXct(
            as.character(date),
            tz = "UTC"
          )
        ) *
          1000
      }

      for (i in seq_len(nrow(edges))) {
        parent <- dated[
          match(edges$from[i], dated$record_id),
          ,
          drop = FALSE
        ]

        child <- dated[
          match(edges$to[i], dated$record_id),
          ,
          drop = FALSE
        ]

        figure <- plotly::add_trace(
          figure,
          x = c(parent$date, child$date),
          y = c(parent$y, child$y),
          type = "scatter",
          mode = "lines",
          line = list(
            color = "#A5AFBA",
            width = 1.5
          ),
          hoverinfo = "skip",
          showlegend = FALSE
        )

        annotations[[length(annotations) + 1L]] <- list(
          x = date_milliseconds(child$date),
          y = child$y[[1L]],
          ax = date_milliseconds(parent$date),
          ay = parent$y[[1L]],
          xref = "x",
          yref = "y",
          axref = "x",
          ayref = "y",
          text = "",
          showarrow = TRUE,
          arrowhead = 2,
          arrowsize = 0.7,
          arrowwidth = 1.2,
          arrowcolor = "#A5AFBA"
        )
      }

      for (role in c(TRUE, FALSE)) {
        group <- dated[
          dated$is_index == role,
          ,
          drop = FALSE
        ]

        if (!nrow(group)) {
          next
        }

        figure <- plotly::add_trace(
          figure,
          data = group,
          x = ~date,
          y = ~y,
          customdata = ~record_id,
          text = ~hover,
          type = "scatter",
          mode = "markers",
          name = if (role) "Index" else "Similar encounter",
          hoverinfo = "text",

          marker = list(
            size = if (role) 17 else 13,
            color = if (role) "#D87878" else "#77A9D6",

            line = list(
              color = if (role) "#9B3030" else "#286396",
              width = 1.5
            )
          )
        )
      }

      figure <- plotly::layout(
        figure,

        xaxis = list(
          title = "Encounter date",
          type = "date"
        ),

        yaxis = list(
          title = "",
          showticklabels = FALSE,
          zeroline = FALSE,
          showgrid = FALSE
        ),

        annotations = annotations,
        hovermode = "closest",
        legend = list(orientation = "h"),
        margin = list(l = 20, r = 20, t = 20, b = 60)
      )

      finalize_timeline(figure)
    })

    shiny::observeEvent(input$timeline_node, {
      selected <- input$timeline_node
      cohort <- active()

      if (
        !valid_scalar_text(selected) ||
          is.null(cohort) ||
          !selected %in% names(cohort$members)
      ) {
        return()
      }

      if (valid_id(selected, records())) {
        open_details(selected)
      } else {
        shiny::showNotification(
          "This saved cohort member is not present in the current import.",
          type = "warning"
        )
      }
    })

    
# --------------------------------------------------------------
    # Export
    # --------------------------------------------------------------

    output$export <- shiny::downloadHandler(
      filename = function() {
        "investigation_cohort.csv"
      },

      content = function(file) {
        cohort <- active()
        members <- member_data()

        shiny::req(
          cohort,
          nrow(members) > 0L
        )

        data <- records()
        positions <- match(members$record_id, data$record_id)
        usable <- !is.na(positions)

        export_data <- data[
          positions[usable],
          ,
          drop = FALSE
        ]

        count <- nrow(export_data)

        export_data$cohort_name <- rep(cohort$name, count)
        export_data$is_index <- members$is_index[usable]

        export_data$associated_index_records <-
          members$associated_indexes[usable]

        export_data$inclusion_reason <- members$reason[usable]
        export_data$membership_notes <- members$notes[usable]

        export_data$exported_at <- rep(
          as.character(Sys.time()),
          count
        )

        export_data$association_details <- vapply(
          export_data$record_id,
          function(record_id) {
            as.character(
              jsonlite::toJSON(
                cohort$members[[record_id]]$associations,
                auto_unbox = TRUE,
                null = "null"
              )
            )
          },
          character(1)
        )

        if (any(!usable)) {
          shiny::showNotification(
            paste(
              sum(!usable),
              "saved member(s) were omitted because they are not in the current import."
            ),
            type = "warning",
            duration = 8
          )
        }

        readr::write_csv(
          workflow_csv_safe(export_data),
          file,
          na = ""
        )
      }
    )
  })
}


`%||%` <- function(x, y) {
  if (is.null(x) || !length(x)) y else x
}