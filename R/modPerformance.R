# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of Pegasus
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and

# Empty databases / phenotypeIds mean "no restriction".
# cohortDefinitionIds is optional and likewise empty for no restriction.
filterEvaluations <- function(data, evalTypes, sources, databases, phenotypeIds, minPpv, minSensitivity,
                              cohortDefinitionIds = NULL) {
  # A missing measure passes a threshold of 0 and fails any other. Without the NA handling an NA condition would
  # subset to a row of NAs.
  atLeast <- function(value, threshold) if (threshold <= 0) rep(TRUE, length(value)) else !is.na(value) & value >= threshold
  keep <- data$evaluationType %in% evalTypes &
    data$cdSourceType %in% sources &
    atLeast(data$ppv, minPpv / 100) &
    atLeast(data$sensitivity, minSensitivity / 100)
  if (length(databases) > 0) {
    keep <- keep & data$databaseLabel %in% databases
  }
  if (length(phenotypeIds) > 0) {
    keep <- keep & data$phenotypeId %in% as.integer(phenotypeIds)
  }
  if (length(cohortDefinitionIds) > 0) {
    keep <- keep & data$cohortDefinitionId %in% as.integer(cohortDefinitionIds)
  }
  data[keep, , drop = FALSE]
}

# A multi-select dropdown. The list is attached to the page body so the card does not clip it.
filterPicker <- function(inputId, label, noneSelectedText, liveSearch = FALSE) {
  shinyWidgets::pickerInput(
    inputId,
    label,
    choices = character(0),
    multiple = TRUE,
    width = "100%",
    options = shinyWidgets::pickerOptions(
      container = "body",
      liveSearch = liveSearch,
      actionsBox = TRUE,
      selectedTextFormat = "count > 2",
      noneSelectedText = noneSelectedText
    )
  )
}

performanceUi <- function(id) {
  ns <- NS(id)
  tagList(
    # Filters on the left half, the plots on the right, so the scatter can be square.
    # The cards do not fill the height, so they take the room their contents need.
    bslib::layout_columns(
      col_widths = c(4, 8),
      fill = FALSE,
      bslib::card(
        fill = FALSE,
        bslib::card_header("Filters"),
        bslib::card_body(
          fillable = FALSE,
          fill = FALSE,
          bslib::layout_columns(
            col_widths = c(6, 6),
            fill = FALSE,
            filterPicker(ns("phenotypes"), "Phenotypes", "All evaluated phenotypes", liveSearch = TRUE),
            filterPicker(ns("databases"), "Databases", "All databases"),
            filterPicker(ns("evalTypes"), "Evaluation type", "None selected"),
            filterPicker(ns("sources"), "Source type", "None selected")
          ),
          bslib::layout_columns(
            col_widths = c(6, 6),
            fill = FALSE,
            sliderInput(ns("minPpv"), "Minimum PPV (%)", min = 0, max = 100, value = 0, step = 5, width = "100%"),
            sliderInput(ns("minSensitivity"), "Minimum sensitivity (%)", min = 0, max = 100, value = 0, step = 5, width = "100%")
          ),
          bslib::input_switch(ns("showCi"), "Show 95% confidence intervals", value = FALSE)
        )
      ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "PPV vs sensitivity",
        tags$div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
          textOutput(ns("summary")),
          uiOutput(ns("shortlistActions"))
        ),
        scatterPlotOutput(ns("scatter")),
        tags$div(
          class = "d-flex flex-wrap align-items-center column-gap-4",
          radioButtons(ns("colorBy"), "Color by", choices = colorByChoices, selected = "source", inline = TRUE),
          scrollZoomSwitch(ns("scrollZoom"))
        ),
        helpText("Click a point to open its phenotype, or drag a box around points to select them for the shortlist.",
                 "Only the first three databases get their own color; the rest are grouped as Other databases.")
      ),
      bslib::nav_panel(
        "Compare",
        radioButtons(ns("groupBy"), "Group by", choices = groupByChoices, selected = "database", inline = TRUE),
        scrollZoomSwitch(ns("scrollZoomCompare")),
        plotly::plotlyOutput(ns("comparison"), height = "520px")
      ),
      # The plain wrapper gives the table its natural height; a bare DT output is a fill item and can collapse to nothing
      # in this card, which has no fixed height.
      bslib::nav_panel("Table", tags$div(style = "min-height: 300px;", DT::DTOutput(ns("table"))))
    )
    )
  )
}

performanceServer <- function(id, evaluations, shortlist, onOpenPhenotype, onCompare = function(phenotypeIds) NULL,
                              onOpenCohortDefinition = function(cohortDefinitionId) NULL) {
  moduleServer(id, function(input, output, session) {
    scatterSource <- "performanceScatter"

    databaseOrder <- reactive({
      data <- evaluations()
      unique(data$databaseLabel[order(data$databaseId)])
    })

    # Color slots come from all evaluations, so filtering does not repaint the remaining series.
    sourceLevels <- reactive(orderedLevels(evaluations()$cdSourceType, sourceTypeOrder))
    evaluationTypeLevels <- reactive(orderedLevels(evaluations()$evaluationType, evaluationTypeOrder))

    observeEvent(evaluations(), {
      data <- evaluations()
      evalTypes <- orderedLevels(data$evaluationType, evaluationTypeOrder)
      sources <- orderedLevels(data$cdSourceType, sourceTypeOrder)
      shinyWidgets::updatePickerInput(session, "evalTypes", choices = evalTypes, selected = evalTypes)
      shinyWidgets::updatePickerInput(session, "sources", choices = sources, selected = sources)
      shinyWidgets::updatePickerInput(session, "databases", choices = databaseOrder(), selected = character(0))
      phenotypeNames <- data[!duplicated(data$phenotypeId), c("phenotypeId", "phenotypeName")]
      phenotypeNames <- phenotypeNames[order(phenotypeNames$phenotypeName), ]
      shinyWidgets::updatePickerInput(
        session,
        "phenotypes",
        choices = stats::setNames(phenotypeNames$phenotypeId, phenotypeNames$phenotypeName),
        selected = character(0)
      )
    })

    filtered <- reactive({
      filterEvaluations(
        evaluations(),
        evalTypes = input$evalTypes,
        sources = input$sources,
        databases = input$databases,
        phenotypeIds = input$phenotypes,
        minPpv = input$minPpv,
        minSensitivity = input$minSensitivity
      )
    })

    output$summary <- renderText({
      data <- filtered()
      sprintf(
        "%s evaluations of %s phenotypes",
        format(nrow(data), big.mark = ","),
        format(length(unique(data$phenotypeId)), big.mark = ",")
      )
    })

    output$scatter <- plotly::renderPlotly({
      req(input$colorBy)
      buildScatter(
        filtered(),
        colorBy = input$colorBy,
        showCi = isTRUE(input$showCi),
        databaseOrder = databaseOrder(),
        sourceLevels = sourceLevels(),
        evaluationTypeLevels = evaluationTypeLevels(),
        source = scatterSource,
        scrollZoom = input$scrollZoom
      )
    })

    output$comparison <- plotly::renderPlotly({
      req(input$groupBy)
      buildComparison(filtered(), groupBy = input$groupBy, databaseOrder = databaseOrder(), scrollZoom = input$scrollZoomCompare)
    })

    selectedPhenotypeIds <- reactiveVal(integer(0))

    # A new filter slice redraws the plot, which clears the box selection in the browser.
    observeEvent(filtered(), selectedPhenotypeIds(integer(0)))

    observeEvent(plotly::event_data("plotly_selected", source = scatterSource), {
      selected <- plotly::event_data("plotly_selected", source = scatterSource)
      ids <- if (is.null(selected) || NROW(selected) == 0) integer(0) else parsePointKey(selected$customdata)$phenotypeId
      selectedPhenotypeIds(unique(ids[!is.na(ids)]))
    }, ignoreNULL = FALSE)

    output$shortlistActions <- renderUI({
      inView <- length(unique(filtered()$phenotypeId))
      selected <- length(selectedPhenotypeIds())
      tags$div(
        class = "d-flex flex-wrap gap-2",
        if (selected > 0) {
          actionButton(session$ns("addSelected"), sprintf("Add %d selected to shortlist", selected),
                       icon = icon("plus"), class = "btn-primary btn-sm")
        },
        if (selected >= 2) {
          actionButton(session$ns("compareSelected"), sprintf("Compare %d selected", selected),
                       icon = icon("code-compare"), class = "btn-outline-primary btn-sm")
        },
        actionButton(session$ns("addInView"), sprintf("Add all %d in view to shortlist", inView),
                     icon = icon("plus"), class = "btn-outline-primary btn-sm")
      )
    })

    observeEvent(input$addSelected, notifyAdded(addToShortlist(shortlist, selectedPhenotypeIds())))
    observeEvent(input$compareSelected, {
      ids <- selectedPhenotypeIds()
      if (length(ids) > maxComparedPhenotypes) {
        showNotification(sprintf("Select at most %d phenotypes to compare.", maxComparedPhenotypes), type = "warning")
        return()
      }
      onCompare(ids)
    })
    observeEvent(input$addInView, notifyAdded(addToShortlist(shortlist, filtered()$phenotypeId)))

    observeEvent(plotly::event_data("plotly_click", source = scatterSource), {
      clicked <- plotly::event_data("plotly_click", source = scatterSource)
      key <- parsePointKey(clicked$customdata[1])
      if (length(key$cohortDefinitionId) == 1 && !is.na(key$cohortDefinitionId)) {
        onOpenCohortDefinition(key$cohortDefinitionId)
      } else if (length(key$phenotypeId) == 1 && !is.na(key$phenotypeId)) {
        onOpenPhenotype(key$phenotypeId)
      }
    })

    output$table <- DT::renderDT({
      data <- filtered()
      filterableTable(
        data.frame(
          Phenotype = entityLink("phenotype", data$phenotypeId, data$phenotypeName),
          Cohort = entityLink("cohort_definition", data$cohortDefinitionId, data$cohortDefinitionName),
          Source = htmltools::htmlEscape(data$cdSourceType),
          Database = htmltools::htmlEscape(data$databaseLabel),
          "Evaluation type" = htmltools::htmlEscape(data$evaluationType),
          Subjects = data$cohortSubjects,
          "PPV (%)" = toPercent(data$ppv),
          "Sensitivity (%)" = toPercent(data$sensitivity),
          "F1 (%)" = toPercent(f1Score(data$ppv, data$sensitivity)),
          check.names = FALSE
        ),
        escape = FALSE,
        rownames = FALSE,
        selection = "none",
        options = list(pageLength = 25, scrollX = TRUE, order = list(list(8L, "desc")))
      )
    })
  })
}
