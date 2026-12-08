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

# The base URL is the Atlas web UI (e.g. https://host/atlas), as stored in atlas_instance.
atlasLink <- function(baseUrl, type, id) {
  link <- rep("", length(id))
  if (is.null(baseUrl)) {
    return(link)
  }
  hasId <- !is.na(id)
  path <- switch(type, cohort = "cohortdefinition/%d", conceptSet = "conceptset/%d/details")
  link[hasId] <- sprintf(
    '<a href="%s/#/%s" target="_blank" rel="noopener">Atlas</a>',
    htmltools::htmlEscape(sub("/+$", "", baseUrl), attribute = TRUE),
    sprintf(path, as.integer(id[hasId]))
  )
  link
}

# Empty when there is no estimate; the estimate alone when there is no interval.
formatPercentWithInterval <- function(estimate, lower, upper) {
  ifelse(
    is.na(estimate), "",
    ifelse(is.na(lower) | is.na(upper), sprintf("%.1f", 100 * estimate),
           sprintf("%.1f (%.1f-%.1f)", 100 * estimate, 100 * lower, 100 * upper))
  )
}

# Adds one column per database with the overall person count of each concept set. Databases without counts
# get an empty column, so it is visible that nothing has been computed for them.
addPersonCountColumns <- function(conceptSets, personCounts, databases = unique(personCounts$databaseLabel)) {
  for (label in unique(c(databases, personCounts$databaseLabel))) {
    counts <- personCounts[personCounts$databaseLabel == label, , drop = FALSE]
    conceptSets[[label]] <- counts$overallPersons[match(conceptSets$conceptSetId, counts$conceptSetId)]
  }
  conceptSets
}

# Indented JSON for display; text that is not valid JSON is shown as it is.
prettyJson <- function(text) {
  if (is.null(text) || is.na(text) || !nzchar(text)) {
    return("Not available")
  }
  tryCatch(as.character(jsonlite::prettify(text)), error = function(e) text)
}

# Specificity (true negative rate) from the confusion matrix counts; NA when there are no negatives.
specificity <- function(trueNegatives, falsePositives) {
  negatives <- trueNegatives + falsePositives
  ifelse(is.na(negatives) | negatives == 0, NA_real_, trueNegatives / negatives)
}

draftOrValid <- function(valid) {
  ifelse(valid == 1, "Valid", "Draft (awaiting validation)")
}

# One row per cohort definition with what its evaluations show (best values over all databases and types).
summarizeCohorts <- function(cohorts, evaluations) {
  cohorts$evaluationCount <- vapply(cohorts$cohortDefinitionId, function(id) sum(evaluations$cohortDefinitionId == id), 1L)
  best <- function(column) {
    vapply(cohorts$cohortDefinitionId, function(id) {
      values <- evaluations[[column]][evaluations$cohortDefinitionId == id]
      if (length(values) == 0 || all(is.na(values))) NA_real_ else max(values, na.rm = TRUE)
    }, 1)
  }
  evaluations$f1 <- f1Score(evaluations$ppv, evaluations$sensitivity)
  cohorts$bestPpv <- best("ppv")
  cohorts$bestSensitivity <- best("sensitivity")
  cohorts$bestF1 <- best("f1")
  cohorts
}

# The evaluation columns shared by the phenotype and the cohort definition pages, as HTML (text is escaped,
# so tables built from it use escape = FALSE). The cohort column is a link, and is left out when the table is
# already about a single cohort.
evaluationTable <- function(evaluations, linkCohorts = TRUE) {
  table <- data.frame(
    Cohort = if (linkCohorts) {
      entityLink("cohort_definition", evaluations$cohortDefinitionId, evaluations$cohortDefinitionName)
    } else {
      htmltools::htmlEscape(evaluations$cohortDefinitionName)
    },
    Source = htmltools::htmlEscape(evaluations$cdSourceType),
    Database = htmltools::htmlEscape(evaluations$databaseLabel),
    "Evaluation type" = htmltools::htmlEscape(evaluations$evaluationType),
    Subjects = evaluations$cohortSubjects,
    "PPV % (95% CI)" = formatPercentWithInterval(evaluations$ppv, evaluations$ppvLb, evaluations$ppvUb),
    "Sensitivity % (95% CI)" = formatPercentWithInterval(
      evaluations$sensitivity, evaluations$sensitivityLb, evaluations$sensitivityUb
    ),
    "F1 %" = round(100 * f1Score(evaluations$ppv, evaluations$sensitivity), 1),
    "Specificity %" = round(100 * specificity(evaluations$trueNegatives, evaluations$falsePositives), 1),
    TP = evaluations$truePositives,
    FP = evaluations$falsePositives,
    FN = evaluations$falseNegatives,
    TN = evaluations$trueNegatives,
    check.names = FALSE
  )
  if (!linkCohorts) {
    table$Cohort <- NULL
  }
  table
}

metaDataLabel <- function(value) {
  if (is.null(value) || is.na(value)) return("Not recorded")
  paste0(toupper(substring(tolower(gsub("_", " ", value)), 1, 1)), substring(tolower(gsub("_", " ", value)), 2))
}

# Long format (one row per attribute) so the table reads like a fact sheet. Yes/no flags are stored as 0/1.
phenotypeMetaDataTable <- function(metaData) {
  if (is.null(metaData) || nrow(metaData) == 0) {
    return(data.frame(Attribute = character(0), Value = character(0)))
  }
  row <- metaData[1, ]
  # Databases created before a column existed give NULL for it
  missing <- function(value) is.null(value) || is.na(value)
  yesNo <- function(value) if (missing(value)) "Not recorded" else if (value == 1) "Yes" else "No"
  number <- function(value, unit) if (missing(value)) "Not recorded" else paste(value, unit)
  data.frame(
    Attribute = c(
      "Pharmacovigilance outcome", "Clinical course", "Expected care setting", "Sex constraint",
      "Minimum age", "Maximum age", "Minimum gap between episodes",
      "Recommended cohort exit", "Recommended exit window",
      "Has discrete recorded symptoms", "Requires a diagnostic test or procedure",
      "Requires active treatment within 30 days", "Expects condition-specific follow-up or sequelae within 1 year"
    ),
    Value = c(
      metaDataLabel(row$isPharmacovigilanceOutcome), metaDataLabel(row$clinicalCourse),
      metaDataLabel(row$expectedCareSetting), metaDataLabel(row$sexConstraint),
      number(row$minAgeYears, "years"), number(row$maxAgeYears, "years"),
      number(row$minimumInterepisodeGapDays, "days"),
      metaDataLabel(row$recommendedCohortExit), number(row$recommendedExitDays, "days"),
      yesNo(row$hasDiscreteRecordedSymptoms), yesNo(row$requiresDiagnosticTestOrProcedure),
      yesNo(row$requiresActiveTreatmentWithin30d), yesNo(row$expectsConditionSpecificFollowupOrSequelae1yr)
    )
  )
}

phenotypeColorByChoices <- c(
  "Source type" = "source", "Cohort definition" = "cohort", "Database" = "database", "Evaluation type" = "evaluationType"
)

phenotypeDetailUi <- function(id) {
  ns <- NS(id)
  tagList(
    actionButton(ns("back"), "All phenotypes", icon = icon("arrow-left"), class = "btn-outline-primary mb-3"),
    uiOutput(ns("header")),
    bslib::navset_card_tab(
      id = ns("tabs"),
      height = "80vh",
      bslib::nav_panel(
        "Cohort comparison",
        # Filters on the left half, the plot on the right, so the scatter can be square.
        bslib::layout_columns(
          col_widths = c(4, 8),
          fill = FALSE,
          tags$div(
            bslib::layout_columns(
              col_widths = c(6, 6),
              fill = FALSE,
              filterPicker(ns("cohortDefinitions"), "Cohort definitions", "All cohort definitions", liveSearch = TRUE),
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
            bslib::input_switch(ns("showCi"), "Show 95% confidence intervals", value = TRUE)
          ),
          # The plot and the table of the same filtered evaluations take turns in this column, so both stay next to
          # the filters and neither has to be scrolled to.
          tags$div(
            tags$div(
              class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-2",
              tags$div(
                class = "d-flex flex-wrap align-items-center gap-2",
                textOutput(ns("summary"), inline = TRUE),
                uiOutput(ns("selectionBar"), inline = TRUE)
              ),
              shinyWidgets::radioGroupButtons(
                ns("comparisonView"), NULL,
                choiceNames = list(tagList(icon("chart-line"), " Plot"), tagList(icon("table"), " Table")),
                choiceValues = c("plot", "table"),
                selected = "plot", size = "sm", status = "outline-primary"
              )
            ),
            bslib::navset_hidden(
              id = ns("comparisonPanels"),
              bslib::nav_panel_hidden(
                "plot",
                scatterPlotOutput(ns("scatter"), height = "calc(80vh - 330px)"),
                tags$div(
                  class = "d-flex flex-wrap align-items-center column-gap-4",
                  radioButtons(ns("colorBy"), "Color by", choices = phenotypeColorByChoices, selected = "source", inline = TRUE),
                  scrollZoomSwitch(ns("scrollZoom"))
                ),
                helpText("Click a point to open its cohort definition, or drag a box around points to narrow the table to them.")
              ),
              bslib::nav_panel_hidden(
                "table",
                tags$div(style = "min-height: 300px;", DT::DTOutput(ns("evaluations")))
              )
            )
          )
        )
      ),
      bslib::nav_panel("Cohort definitions", DT::DTOutput(ns("cohorts"))),
      bslib::nav_panel("Concept sets", DT::DTOutput(ns("conceptSets"))),
      bslib::nav_panel("Person counts", DT::DTOutput(ns("personCounts"))),
      bslib::nav_panel("Draft targets", DT::DTOutput(ns("draftTargets"))),
      bslib::nav_panel("Metadata", DT::DTOutput(ns("metaData")))
    )
  )
}

phenotypeDetailServer <- function(id, connectionPool, databaseSchema, phenotypes, phenotypeId, shortlist, navigate, onRefine) {
  # Evaluate eagerly so a missing argument fails at startup instead of on the first click.
  force(onRefine)
  moduleServer(id, function(input, output, session) {
    observeEvent(input$back, navigate())
    observeEvent(input$toggleShortlist, toggleShortlist(shortlist, phenotypeId()))
    observeEvent(input$refine, onRefine(phenotypeId()))

    # Every newly opened phenotype starts on the cohort comparison, not on the previous phenotype's tab.
    observeEvent(phenotypeId(), bslib::nav_select("tabs", "Cohort comparison", session = session))

    observeEvent(input$comparisonView, bslib::nav_select("comparisonPanels", input$comparisonView, session = session))

    phenotype <- reactive({
      req(phenotypeId())
      data <- phenotypes()
      data[data$phenotypeId == phenotypeId(), , drop = FALSE]
    })

    details <- reactive({
      req(phenotypeId(), nrow(phenotype()) == 1)
      tryCatch(
        withConnection(connectionPool, function(connection) {
          getPhenotypeDetails(connection, databaseSchema, phenotypeId())
        }),
        error = function(e) {
          showNotification(paste("Unable to load phenotype details:", conditionMessage(e)), type = "error")
          NULL
        }
      )
    })

    output$header <- renderUI({
      req(phenotypeId())
      row <- phenotype()
      if (nrow(row) != 1) {
        return(tags$div(class = "alert alert-warning", sprintf("Phenotype %d was not found.", phenotypeId())))
      }
      detail <- details()
      onShortlist <- row$phenotypeId %in% shortlist()
      tagList(
        tags$div(
          class = "d-flex justify-content-between align-items-start",
          tags$h3(row$phenotypeName, HTML(" "), HTML(statusBadge(row$status))),
          tags$div(
            class = "d-flex gap-2",
            copyLinkButton(list(page = "phenotype", id = row$phenotypeId)),
            actionButton(session$ns("refine"), "Refine this", icon = icon("pen"), class = "btn-outline-primary"),
            actionButton(
              session$ns("toggleShortlist"),
              if (onShortlist) "Remove from shortlist" else "Add to shortlist",
              icon = icon(if (onShortlist) "minus" else "plus"),
              class = if (onShortlist) "btn-secondary" else "btn-primary"
            )
          )
        ),
        tags$p(
          class = "text-muted small",
          sprintf("ID %s | Created by %s on %s UTC", row$phenotypeId, row$creator, formatTimestamp(row$timeCreated))
        ),
        if (!is.null(detail)) {
          tags$p(
            class = "small",
            "Refined from: ", entityLinkList("phenotype", detail$parents$phenotypeId, detail$parents$phenotypeName),
            " | Refined into: ", entityLinkList("phenotype", detail$children$phenotypeId, detail$children$phenotypeName)
          )
        },
        tags$div(
          class = "card card-body bg-body-tertiary mb-3",
          tags$h6("Clinical definition"),
          tags$p(class = "mb-0", style = "white-space: pre-wrap; max-height: 12em; overflow: auto;", row$clinicalDefinition)
        )
      )
    })

    # orderBy names the column to sort on (highest first) when the table opens.
    showTable <- function(data, emptyMessage, ..., orderBy = NULL) {
      options <- list(pageLength = 25, language = list(emptyTable = emptyMessage))
      if (!is.null(orderBy)) {
        options$order <- orderByColumn(data, orderBy)
      }
      filterableTable(
        data,
        rownames = FALSE,
        selection = "none",
        options = options,
        ...
      )
    }

    scatterSource <- "phenotypeScatter"

    # Every newly opened phenotype starts with all of its evaluations in view.
    observeEvent(details(), {
      detail <- details()
      data <- detail$evaluations
      evalTypes <- orderedLevels(data$evaluationType, evaluationTypeOrder)
      sources <- orderedLevels(data$cdSourceType, sourceTypeOrder)
      shinyWidgets::updatePickerInput(session, "evalTypes", choices = evalTypes, selected = evalTypes)
      shinyWidgets::updatePickerInput(session, "sources", choices = sources, selected = sources)
      shinyWidgets::updatePickerInput(session, "databases", choices = unique(data$databaseLabel[order(data$databaseId)]),
                                      selected = character(0))
      cohorts <- detail$cohorts[order(detail$cohorts$cohortDefinitionName), , drop = FALSE]
      shinyWidgets::updatePickerInput(
        session,
        "cohortDefinitions",
        choices = stats::setNames(cohorts$cohortDefinitionId, cohorts$cohortDefinitionName),
        selected = character(0)
      )
      updateSliderInput(session, "minPpv", value = 0)
      updateSliderInput(session, "minSensitivity", value = 0)
    })

    # Pickers that have not been filled yet (NULL) count as unrestricted.
    filteredEvaluations <- reactive({
      detail <- details()
      req(detail)
      data <- detail$evaluations
      filterEvaluations(
        data,
        evalTypes = if (is.null(input$evalTypes)) unique(data$evaluationType) else input$evalTypes,
        sources = if (is.null(input$sources)) unique(data$cdSourceType) else input$sources,
        databases = input$databases,
        phenotypeIds = integer(0),
        minPpv = if (is.null(input$minPpv)) 0 else input$minPpv,
        minSensitivity = if (is.null(input$minSensitivity)) 0 else input$minSensitivity,
        cohortDefinitionIds = input$cohortDefinitions
      )
    })

    # Points boxed on the plot narrow the table to those evaluations (cohort definition and evaluationKey). A new filter slice
    # redraws the plot, which clears the box in the browser, so the selection is cleared with it.
    selectedEvaluations <- reactiveVal(character(0))
    observeEvent(filteredEvaluations(), selectedEvaluations(character(0)))
    # Clearing also redraws the plot, to take the box away.
    plotVersion <- reactiveVal(0)
    observeEvent(input$clearSelection, {
      selectedEvaluations(character(0))
      plotVersion(plotVersion() + 1)
    })
    observeEvent(plotly::event_data("plotly_selected", source = scatterSource), {
      selected <- plotly::event_data("plotly_selected", source = scatterSource)
      keys <- if (is.null(selected) || NROW(selected) == 0) {
        character(0)
      } else {
        parsed <- parsePointKey(selected$customdata)
        ifelse(is.na(parsed$evaluation), NA_character_, paste(parsed$cohortDefinitionId, parsed$evaluation, sep = "#"))
      }
      selectedEvaluations(unique(keys[!is.na(keys)]))
    }, ignoreNULL = FALSE)
    observeEvent(input$showSelection, shinyWidgets::updateRadioGroupButtons(session, "comparisonView", selected = "table"))

    tableEvaluations <- reactive({
      data <- filteredEvaluations()
      selected <- selectedEvaluations()
      if (length(selected) == 0) {
        return(data)
      }
      keys <- paste(data$cohortDefinitionId, evaluationKey(data$databaseId, data$evaluationType), sep = "#")
      data[keys %in% selected, , drop = FALSE]
    })

    output$selectionBar <- renderUI({
      count <- nrow(tableEvaluations())
      if (length(selectedEvaluations()) == 0) {
        return(NULL)
      }
      tags$span(
        class = "badge text-bg-primary d-inline-flex align-items-center gap-2 fw-normal",
        sprintf("%d selected", count),
        if (!identical(input$comparisonView, "table")) {
          tags$a(href = "#", class = "link-light",
                 onclick = sprintf("Shiny.setInputValue('%s', Date.now()); return false;", session$ns("showSelection")),
                 "View in table")
        },
        tags$a(href = "#", class = "link-light", title = "Show all evaluations again",
               onclick = sprintf("Shiny.setInputValue('%s', Date.now()); return false;", session$ns("clearSelection")),
               icon("xmark"), " Clear")
      )
    })

    output$summary <- renderText({
      data <- filteredEvaluations()
      sprintf(
        "%s evaluations of %s cohort definitions",
        format(nrow(data), big.mark = ","),
        format(length(unique(data$cohortDefinitionId)), big.mark = ",")
      )
    })

    output$scatter <- plotly::renderPlotly({
      detail <- details()
      req(detail, input$colorBy)
      plotVersion()
      all <- detail$evaluations
      # Color slots come from all evaluations, so filtering does not repaint the remaining series.
      buildScatter(
        filteredEvaluations(),
        colorBy = input$colorBy,
        showCi = isTRUE(input$showCi),
        databaseOrder = unique(all$databaseLabel[order(all$databaseId)]),
        sourceLevels = orderedLevels(all$cdSourceType, sourceTypeOrder),
        evaluationTypeLevels = orderedLevels(all$evaluationType, evaluationTypeOrder),
        cohortLevels = orderedLevels(all$cohortDefinitionName, character(0)),
        source = scatterSource,
        clickable = TRUE,
        selectable = TRUE,
        emptyMessage = if (nrow(all) == 0) {
          "No cohort definition of this phenotype has been evaluated."
        } else {
          "No evaluations match the current filters."
        },
        scrollZoom = input$scrollZoom
      )
    })

    observeEvent(plotly::event_data("plotly_click", source = scatterSource), {
      clicked <- plotly::event_data("plotly_click", source = scatterSource)
      key <- parsePointKey(clicked$customdata[1])
      if (length(key$cohortDefinitionId) == 1 && !is.na(key$cohortDefinitionId)) {
        navigate("cohort_definition", key$cohortDefinitionId)
      }
    })

    output$evaluations <- DT::renderDT({
      detail <- details()
      req(detail)
      showTable(
        evaluationTable(tableEvaluations()),
        "No evaluations match the current filters.",
        escape = FALSE,
        orderBy = "F1 %"
      )
    })

    output$cohorts <- DT::renderDT({
      detail <- details()
      req(detail)
      cohorts <- summarizeCohorts(detail$cohorts, detail$evaluations)
      showTable(
        data.frame(
          Name = entityLink("cohort_definition", cohorts$cohortDefinitionId, cohorts$cohortDefinitionName),
          Source = htmltools::htmlEscape(cohorts$cdSourceType),
          Status = draftOrValid(cohorts$valid),
          Evaluations = cohorts$evaluationCount,
          "Best PPV (%)" = toPercent(cohorts$bestPpv),
          "Best sensitivity (%)" = toPercent(cohorts$bestSensitivity),
          "Best F1 (%)" = toPercent(cohorts$bestF1),
          Atlas = atlasLink(detail$atlasBaseUrl, "cohort", cohorts$atlasCohortDefinitionId),
          check.names = FALSE
        ),
        "No cohort definitions for this phenotype.",
        escape = FALSE,
        orderBy = "Best F1 (%)"
      )
    })

    output$conceptSets <- DT::renderDT({
      detail <- details()
      req(detail)
      conceptSets <- addPersonCountColumns(detail$conceptSets, detail$personCounts, detail$databaseNames)
      databaseColumns <- setdiff(names(conceptSets), names(detail$conceptSets))
      table <- data.frame(
        Name = entityLink("concept_set", conceptSets$conceptSetId, conceptSets$conceptSetName),
        Pertains = htmltools::htmlEscape(conceptSets$pertains),
        Category = htmltools::htmlEscape(conceptSets$category),
        Source = htmltools::htmlEscape(conceptSets$csSourceType),
        Status = draftOrValid(conceptSets$valid),
        Descendants = ifelse(conceptSets$hasDescendants == 1, "Yes", "No"),
        check.names = FALSE
      )
      for (column in databaseColumns) {
        table[[paste(column, "persons")]] <- conceptSets[[column]]
      }
      table$Atlas <- atlasLink(detail$atlasBaseUrl, "conceptSet", conceptSets$atlasConceptSetId)
      result <- showTable(table, "No concept sets for this phenotype.", escape = FALSE)
      if (length(databaseColumns) > 0) {
        result <- DT::formatRound(result, paste(databaseColumns, "persons"), digits = 0)
      }
      result
    })

    output$personCounts <- DT::renderDT({
      detail <- details()
      req(detail)
      counts <- detail$personCounts
      names <- detail$conceptSets$conceptSetName[match(counts$conceptSetId, detail$conceptSets$conceptSetId)]
      result <- showTable(
        data.frame(
          "Concept set" = entityLink("concept_set", counts$conceptSetId, names),
          Database = htmltools::htmlEscape(counts$databaseLabel),
          Overall = counts$overallPersons,
          Condition = counts$conditionPersons,
          Procedure = counts$procedurePersons,
          Drug = counts$drugPersons,
          Device = counts$devicePersons,
          Measurement = counts$measurementPersons,
          Observation = counts$observationPersons,
          Visit = counts$visitPersons,
          check.names = FALSE
        ),
        "No person counts are stored for this phenotype's concept sets (the concept_set_person_count table has no rows for them).",
        escape = FALSE
      )
      DT::formatRound(result, c("Overall", "Condition", "Procedure", "Drug", "Device", "Measurement", "Observation", "Visit"), digits = 0)
    })

    output$metaData <- DT::renderDT({
      detail <- details()
      req(detail)
      showTable(phenotypeMetaDataTable(detail$metaData), "No metadata is recorded for this phenotype.")
    })

    output$draftTargets <- DT::renderDT({
      detail <- details()
      req(detail)
      targets <- detail$draftTargets
      showTable(
        data.frame(
          Pertains = targets$pertains,
          Category = targets$category,
          Term = targets$term,
          "Concept ID" = targets$conceptId,
          "Concept name" = targets$conceptName,
          Domain = targets$domainId,
          Vocabulary = targets$vocabularyId,
          "Match type" = targets$matchType,
          check.names = FALSE
        ),
        "No draft targets for this phenotype."
      )
    })

  })
}
