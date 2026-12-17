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
# limitations under the License.

# Run Pegasus (Beta): requests a run of the backend pipeline with explicit parameters, and is where phenotypes are
# created, refined and evaluated. The app writes a row to pegasus_run_request (see sql/CreateProgressTables.sql) and the
# backend's queue poller turns it into a run, which then shows up in the progress button on the Browse tab. Only
# parameters the backend accepts are sent; the cohort definitions box (pasted Circe JSON or Atlas imports, see
# atlasImport.R) is a preview of what is coming. The language models and core count are not set here: the backend's
# defaults apply and only an admin changes them.

# The steps of the backend pipeline, in order. Keep in step with Pegasus::createCohortDefinitionsAndEvaluateSteps; the
# summary panel lists them so users can see what a launch will do.
launchPipelineSteps <- c(
  "Phenotype metadata",
  "Concept set targets",
  "Concept set target definitions",
  "Concept sets",
  "Concept set person counts",
  "Keeper reference cohorts",
  "Cohort definitions (MonoFlow agent)",
  "Cohort definitions (templates)",
  "Evaluation"
)

# The name of the tab, which other tabs use to send the user back to it.
launchTabName <- "Run Pegasus (Beta)"

# The step user-supplied cohort definitions would add. The backend does not run it yet, so the summary shows it
# greyed out; it goes before the evaluation because the definition has to exist to be evaluated.
launchUserDefinitionStep <- "Your cohort definitions"

# The cohort creation approaches a user can switch off. If neither is chosen the run only evaluates (the concept sets are
# still created and counted).
# The values are the ones Pegasus::processRequest takes for cohortCreationApproaches.
launchCohortCreationChoices <- c("Templates" = "templates", "MonoFlow (LLM agent)" = "monoflow")
launchCohortCreationSteps <- c(
  templates = "Cohort definitions (templates)",
  monoflow = "Cohort definitions (MonoFlow agent)"
)

launchSummarySteps <- function(cohortCreation = unname(launchCohortCreationChoices)) {
  skipped <- unname(launchCohortCreationSteps[setdiff(names(launchCohortCreationSteps), cohortCreation)])
  steps <- setdiff(launchPipelineSteps, skipped)
  evaluation <- length(steps)
  c(steps[-evaluation], launchUserDefinitionStep, steps[evaluation])
}

launchIntents <- c("New phenotype" = "NEW_PHENOTYPE", "Re-run an existing phenotype" = "RERUN")

blankToNa <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(trimws(x))) NA_character_ else trimws(x)
}

# What has to be right before a run can be launched, one row per check (ok, and what is wrong when it is not).
launchChecklist <- function(intent, name, description, phenotypeId, databaseIds, existingNames,
                            hasActiveRun = FALSE, signedIn = TRUE) {
  check <- function(item, ok, detail = "") data.frame(item = item, ok = isTRUE(ok), detail = if (isTRUE(ok)) "" else detail)
  name <- trimws(if (is.null(name)) "" else name)
  description <- trimws(if (is.null(description)) "" else description)
  phenotypeId <- if (is.null(phenotypeId) || length(phenotypeId) == 0) NA_integer_ else phenotypeId
  rows <- list(check("Signed in", signedIn, "You are not logged in."))
  if (identical(intent, "NEW_PHENOTYPE") && !is.na(phenotypeId)) {
    # The phenotype was already saved by the refinement wizard, so only the run settings remain.
    rows <- c(rows, list(check("Phenotype saved", TRUE)))
  } else if (identical(intent, "NEW_PHENOTYPE")) {
    nameOk <- nzchar(name) && !phenotypeNameExists(name, existingNames)
    rows <- c(rows, list(
      check("Phenotype name", nameOk, if (nzchar(name)) "A phenotype with this name already exists." else "Enter a name."),
      check("Clinical definition", nzchar(description), "Enter the clinical definition.")
    ))
  } else {
    rows <- c(rows, list(
      check("Phenotype chosen", !is.na(phenotypeId), "Choose the phenotype to re-run."),
      check("No run in progress", !hasActiveRun, "This phenotype already has a run waiting or in progress.")
    ))
  }
  rows <- c(rows, list(check("Databases", length(databaseIds) > 0, "Choose at least one database.")))
  do.call(rbind, rows)
}

# One row for pegasus_run_request. The model and core settings stay NA, which the backend reads as "use the default":
# users do not choose them, only an admin changes the backend's defaults. The cohort creation approaches go in
# request_options as {"cohortCreationApproaches": [...]}, an empty array when the run only evaluates.
buildRunRequest <- function(runRequestId, intent, phenotypeId, databaseIds, requestedBy,
                            cohortCreation = unname(launchCohortCreationChoices), timeRequested = Sys.time()) {
  attr(timeRequested, "tzone") <- "UTC"
  data.frame(
    runRequestId = as.integer(runRequestId),
    requestType = intent,
    phenotypeId = as.integer(phenotypeId),
    databaseIds = as.character(jsonlite::toJSON(as.integer(databaseIds), auto_unbox = FALSE)),
    llmModel = NA_character_,
    llmFrontierModel = NA_character_,
    maxCores = NA_integer_,
    requestOptions = as.character(jsonlite::toJSON(
      list(cohortCreationApproaches = as.list(as.character(cohortCreation))), auto_unbox = TRUE
    )),
    requestedBy = requestedBy,
    timeRequested = timeRequested,
    status = "REQUESTED",
    runId = NA_integer_,
    message = NA_character_,
    stringsAsFactors = FALSE
  )
}

# The database ids in a request's database_ids column (a JSON array of database_meta_data ids), as one text per request
# with the databases' labels. An id that is not in the databases table is shown as "#id".
requestDatabaseLabels <- function(json, databases) {
  vapply(json, function(x) {
    ids <- tryCatch(as.integer(jsonlite::fromJSON(x)), error = function(e) integer(0))
    labels <- databases$databaseLabel[match(ids, databases$databaseId)]
    paste(ifelse(is.na(labels), paste0("#", ids), labels), collapse = ", ")
  }, "", USE.NAMES = FALSE)
}

# Saves a request for a phenotype that exists, and returns its id. A new phenotype without an id is created first (draft,
# so it shows in Browse as queued), which also reports a name that is already taken before anything is requested. A new
# phenotype that was already saved (by the refinement wizard) is passed with its id.
submitRunRequest <- function(connection, databaseSchema, intent, phenotypeId = NA_integer_, name = "",
                             description = "", databaseIds, requestedBy,
                             cohortCreation = unname(launchCohortCreationChoices)) {
  if (length(databaseIds) == 0) {
    stop("Choose at least one database.")
  }
  if (identical(intent, "NEW_PHENOTYPE") && is.na(phenotypeId)) {
    phenotypeId <- savePhenotype(connection, databaseSchema, name, description, requestedBy)
  } else if (is.na(phenotypeId)) {
    stop("Choose the phenotype to re-run.")
  }
  runRequestId <- getNextId(connection, databaseSchema, "pegasus_run_request", "run_request_id")
  request <- buildRunRequest(runRequestId, intent, phenotypeId, databaseIds, requestedBy, cohortCreation)
  insertPegasusRows(connection, databaseSchema, "pegasus_run_request", request)
  list(runRequestId = runRequestId, phenotypeId = as.integer(phenotypeId))
}

emptyRunRequests <- function() {
  data.frame(
    runRequestId = integer(0), requestType = character(0), phenotypeId = integer(0), phenotypeName = character(0),
    databaseIds = character(0), requestedBy = character(0), timeRequested = as.POSIXct(character(0)),
    status = character(0), runId = integer(0), runStatus = character(0), message = character(0),
    stringsAsFactors = FALSE
  )
}

getRunRequests <- function(connection, databaseSchema, limit = 200) {
  sql <- "SELECT TOP @limit r.run_request_id,
    r.request_type,
    r.phenotype_id,
    p.phenotype_name,
    r.database_ids,
    r.requested_by,
    r.time_requested,
    r.status,
    r.run_id,
    ru.status AS run_status,
    r.message
  FROM @database_schema.pegasus_run_request r
  INNER JOIN @database_schema.phenotype p
    ON p.phenotype_id = r.phenotype_id
  LEFT JOIN @database_schema.pegasus_run ru
    ON ru.run_id = r.run_id
  ORDER BY r.time_requested DESC, r.run_request_id DESC;"
  queryPegasus(connection, databaseSchema, sql, limit = as.integer(limit))
}

# Where a request is in its life, for the table.
requestStatusLabel <- function(status, runStatus) {
  label <- ifelse(
    status == "REQUESTED", "Waiting for the backend",
    ifelse(status == "REJECTED", "Rejected", ifelse(is.na(runStatus), "Started", tools::toTitleCase(tolower(runStatus))))
  )
  badge <- ifelse(
    status == "REJECTED" | (!is.na(runStatus) & runStatus == "FAILED"), "text-bg-danger",
    ifelse(!is.na(runStatus) & runStatus == "DONE", "text-bg-success", "text-bg-warning")
  )
  sprintf('<span class="badge %s">%s</span>', badge, label)
}

launchUi <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      class = "alert alert-warning py-2",
      tags$strong("Beta. "),
      "Launching writes a request that the backend picks up (it checks every couple of minutes). ",
      "Only the options the backend accepts today are available."
    ),
    bslib::layout_columns(
      col_widths = c(8, 4),
      fill = FALSE,
      tags$div(
        class = "d-flex flex-column gap-3",
        bslib::card(
          fill = FALSE,
          bslib::card_header("1. What do you want to run?"),
          radioButtons(ns("intent"), NULL, choices = launchIntents, selected = "NEW_PHENOTYPE")
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("2. Phenotype"),
          # Like the refinement wizard: a name and an initial definition, which the assistant can refine.
          conditionalPanel(
            condition = sprintf("input['%s'] == 'NEW_PHENOTYPE' && !output['%s']", ns("intent"), ns("hasSaved")),
            tags$div(
              class = "d-flex justify-content-between align-items-center",
              tags$span(class = "text-muted small", "Refine the definition with the assistant, or run it as written."),
              uiOutput(ns("modelBadge"), inline = TRUE)
            ),
            textInput(ns("name"), "Phenotype name", width = "100%"),
            textAreaInput(ns("description"), "Clinical definition (initial definition)", rows = 8, width = "100%"),
            uiOutput(ns("similarNames")),
            actionButton(ns("refine"), "Refine description", icon = icon("wand-magic-sparkles"), class = "btn-outline-primary")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'NEW_PHENOTYPE' && output['%s']", ns("intent"), ns("hasSaved")),
            uiOutput(ns("savedSummary"))
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'RERUN'", ns("intent")),
            shinyWidgets::pickerInput(
              ns("phenotype"), "Phenotype to re-run", choices = c("Choose a phenotype" = ""), multiple = FALSE,
              width = "100%", options = shinyWidgets::pickerOptions(container = "body", liveSearch = TRUE)
            ),
            uiOutput(ns("phenotypeSummary"))
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("3. Databases"),
          shinyWidgets::pickerInput(
            ns("databases"), "Run against", choices = character(0), multiple = TRUE, width = "100%",
            options = shinyWidgets::pickerOptions(
              container = "body", actionsBox = TRUE, selectedTextFormat = "count > 2",
              noneSelectedText = "Choose one or more databases"
            )
          ),
          uiOutput(ns("databasesNote"))
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("4. Cohort creation"),
          checkboxGroupInput(
            ns("cohortCreation"), "Create cohort definitions with",
            choices = launchCohortCreationChoices, selected = unname(launchCohortCreationChoices)
          ),
          helpText(
            "If neither is chosen, no cohort definitions are created and the run only evaluates the existing ones.",
            "Concept sets are still created and counted."
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("5. Cohort definitions (optional)"),
          tags$div(
            class = "alert alert-warning py-2",
            icon("triangle-exclamation"), " ",
            tags$strong("Not supported yet. "),
            "The backend does not run user-supplied cohort definitions yet, so nothing entered here is sent with the launch."
          ),
          helpText("Add one or more cohort definitions, by pasting Circe JSON or by importing them from Atlas."),
          bslib::navset_underline(
            id = ns("definitionSource"),
            bslib::nav_panel(
              "Import from Atlas", value = "atlas",
              tags$div(
                class = "pt-3",
                tags$div(
                  class = "d-flex gap-2 align-items-end",
                  tags$div(
                    class = "flex-grow-1",
                    textInput(
                      ns("atlasIds"), "Atlas cohort ID(s)", width = "100%",
                      placeholder = "e.g. 1234, or several: 1234, 5678 (a cohort definition's Atlas link works too)"
                    )
                  ),
                  tags$div(
                    class = "mb-3",
                    actionButton(ns("fetchAtlas"), "Look up", icon = icon("magnifying-glass"), class = "btn-outline-primary")
                  )
                ),
                uiOutput(ns("atlasSource")),
                uiOutput(ns("atlasPreview"))
              )
            ),
            bslib::nav_panel(
              "Paste JSON", value = "paste",
              tags$div(
                class = "pt-3",
                textInput(ns("cohortName"), "Cohort name", width = "100%"),
                textAreaInput(
                  ns("circeJson"), "Circe JSON", rows = 10, width = "100%",
                  placeholder = "Paste the cohort definition exported from Atlas (Export > JSON)."
                ),
                uiOutput(ns("jsonStatus")),
                actionButton(ns("addPasted"), "Add cohort definition", icon = icon("plus"), class = "btn-outline-primary")
              )
            )
          ),
          tags$hr(),
          uiOutput(ns("definitionList"))
        )
      ),
      bslib::card(
        fill = FALSE,
        style = "position: sticky; top: 1rem;",
        bslib::card_header("Run summary"),
        uiOutput(ns("summary")),
        bslib::card_footer(
          class = "d-flex justify-content-between align-items-center",
          uiOutput(ns("userNote")),
          uiOutput(ns("launchButton"))
        )
      )
    ),
    bslib::card(
      full_screen = TRUE,
      min_height = "420px",
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        "Launches",
        tags$div(
          class = "d-flex gap-3 align-items-center",
          checkboxInput(ns("onlyMine"), "Only my launches", value = FALSE),
          actionButton(ns("refreshRequests"), "Refresh", icon = icon("rotate"), class = "btn-sm")
        )
      ),
      DT::DTOutput(ns("requests"))
    )
  )
}

# The tab's content: the form, and the New phenotype wizard (modCreate.R) that the "Refine description" button opens in
# its place. The wizard is only reachable from here, so it keeps its own ids; launchView switches between the two.
launchTabUi <- function() {
  bslib::navset_hidden(
    id = "launchView",
    bslib::nav_panel_hidden("form", launchUi("launch")),
    bslib::nav_panel_hidden(
      "refine",
      actionButton("launchBack", "Back to Run Pegasus", icon = icon("arrow-left"), class = "btn-outline-primary mb-3"),
      createUi("create")
    )
  )
}

# onRefine(name, definition) opens the refinement wizard, which comes back with preselect = list(id, nonce) once the
# refined phenotype is saved.
launchServer <- function(id, connectionPool, databaseSchema, userName, phenotypes, refreshPhenotypes,
                         onRefine = function(name, definition) NULL, preselect = reactiveVal(NULL),
                         llmConfig = NULL, loginUrl = NULL) {
  moduleServer(id, function(input, output, session) {
    requestsVersion <- reactiveVal(0)
    signedIn <- !is.null(userName)
    # The phenotype saved by the refinement wizard, waiting to be run (NA when there is none).
    savedPhenotypeId <- reactiveVal(NA_integer_)

    # A flag the page reads to switch between the form and the summary of the saved phenotype ("" is false in the browser)
    output$hasSaved <- renderText(if (is.na(savedPhenotypeId())) "" else "yes")
    outputOptions(output, "hasSaved", suspendWhenHidden = FALSE)

    output$modelBadge <- renderUI({
      if (is.null(llmConfig)) return(NULL)
      tags$span(
        class = "badge text-bg-light border fw-normal", title = "The language model used for the refinement",
        icon("microchip"), " ", llmModelLabel(llmConfig)
      )
    })

    observeEvent(preselect(), {
      id <- suppressWarnings(as.integer(preselect()$id))
      if (length(id) == 1 && !is.na(id)) {
        savedPhenotypeId(id)
        updateRadioButtons(session, "intent", selected = "NEW_PHENOTYPE")
        updateTextInput(session, "name", value = "")
        updateTextAreaInput(session, "description", value = "")
      }
    }, ignoreNULL = TRUE)

    observeEvent(input$refine, {
      name <- trimws(input$name)
      if (!nzchar(name)) {
        showNotification("Please enter a phenotype name.", type = "warning")
        return()
      }
      if (phenotypeNameExists(name, phenotypes()$phenotypeName)) {
        showNotification(sprintf("A phenotype named '%s' already exists.", name), type = "error")
        return()
      }
      onRefine(name, input$description)
    })

    observeEvent(input$clearSaved, savedPhenotypeId(NA_integer_))

    # Cohort definitions can be entered (pasted or imported from Atlas, and checked) but are not sent yet: the backend
    # does not take them.
    userDefinitions <- reactiveVal(emptyUserCohortDefinitions())
    hasCohortDefinition <- reactive(nrow(userDefinitions()) > 0)

    addDefinition <- function(name, json, source, atlasId = NA_integer_) {
      updated <- tryCatch(
        addUserCohortDefinition(userDefinitions(), name, json, source, atlasId),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(updated)) {
        return(FALSE)
      }
      if (isTRUE(attr(updated, "duplicate"))) {
        showNotification(sprintf("'%s' is already in the list.", name), type = "warning")
        return(FALSE)
      }
      userDefinitions(updated)
      TRUE
    }

    output$jsonStatus <- renderUI({
      if (!nzchar(trimws(if (is.null(input$circeJson)) "" else input$circeJson))) {
        return(NULL)
      }
      result <- validateCirceJson(input$circeJson)
      tags$p(class = if (result$ok) "text-success small" else "text-danger small", result$message)
    })

    observeEvent(input$addPasted, {
      if (addDefinition(input$cohortName, input$circeJson, "Pasted")) {
        updateTextInput(session, "cohortName", value = "")
        updateTextAreaInput(session, "circeJson", value = "")
      }
    })

    # Atlas: the ids are looked up first and shown, and only added once the user confirms them.
    atlasBaseUrl <- reactive({
      tryCatch(
        withConnection(connectionPool, function(connection) getAtlasBaseUrl(connection, databaseSchema)),
        error = function(e) NULL
      )
    })
    # The WebAPI is found on the first lookup (see resolveWebApi), not when the page opens, so a slow or unreachable
    # Atlas does not hold up the tab.
    atlasApi <- reactiveVal(NULL)
    atlasLookups <- reactiveVal(list())
    hasAtlasSetting <- reactive(!is.null(webApiUrl(atlasBaseUrl())))

    output$atlasSource <- renderUI({
      api <- atlasApi()
      if (!hasAtlasSetting()) {
        tags$div(
          class = "alert alert-info py-2 small",
          "No Atlas is configured (set PEGASUS_WEBAPI_URL, or fill atlas_instance), so cohort definitions can only be pasted."
        )
      } else if (is.null(api)) {
        NULL
      } else if (is.null(api$url)) {
        tags$div(
          class = "alert alert-danger py-2 small",
          "No Atlas WebAPI answered at: ", tags$code(paste(api$tried, collapse = ", ")), ". ",
          "Set PEGASUS_WEBAPI_URL to the WebAPI address (the one Atlas's own requests go to, usually ending in /WebAPI)."
        )
      } else {
        tags$p(class = "small text-muted", "Reading from ", tags$code(api$url), sprintf(" (WebAPI %s)", api$version))
      }
    })

    observeEvent(input$fetchAtlas, {
      parsed <- parseAtlasIds(input$atlasIds)
      if (length(parsed$invalid) > 0) {
        showNotification(
          paste("No Atlas cohort ID found in:", paste(parsed$invalid, collapse = ", ")),
          type = "warning", duration = 15
        )
      }
      if (length(parsed$ids) == 0) {
        if (length(parsed$invalid) == 0) showNotification("Enter one or more Atlas cohort IDs.", type = "warning")
        return()
      }
      if (!hasAtlasSetting()) {
        showNotification("No Atlas is configured.", type = "error")
        return()
      }
      resolved <- atlasApi()
      if (is.null(resolved) || is.null(resolved$url)) {
        resolved <- withProgress(message = "Finding the Atlas WebAPI", cachedResolveWebApi(atlasBaseUrl()))
        atlasApi(resolved)
      }
      if (is.null(resolved$url)) {
        atlasLookups(list())
        return()
      }
      api <- resolved$url
      # A link names the Atlas it came from; one that is not the Atlas the app reads from would look up the wrong
      # cohort definition (or none) under the same id.
      known <- tolower(urlOrigin(c(api, if (!is.null(atlasBaseUrl())) atlasRoot(atlasBaseUrl()))))
      otherHosts <- setdiff(parsed$hosts, known)
      if (length(otherHosts) > 0) {
        showNotification(
          sprintf("The link is to %s, but the app reads from the Atlas at %s. The ids are looked up there.",
                  paste(otherHosts, collapse = ", "), urlOrigin(api)),
          type = "warning", duration = 15
        )
      }
      lookups <- withProgress(message = "Looking up in Atlas", value = 0, {
        lapply(seq_along(parsed$ids), function(i) {
          id <- parsed$ids[i]
          result <- tryCatch(
            fetchAtlasCohortDefinition(api, id),
            error = function(e) list(atlasId = id, error = conditionMessage(e))
          )
          incProgress(1 / length(parsed$ids))
          result
        })
      })
      atlasLookups(lookups)
    })

    output$atlasPreview <- renderUI({
      lookups <- atlasLookups()
      if (length(lookups) == 0) {
        return(NULL)
      }
      found <- Filter(function(x) is.null(x$error), lookups)
      cards <- lapply(seq_along(lookups), function(i) {
        item <- lookups[[i]]
        if (!is.null(item$error)) {
          return(tags$div(class = "alert alert-danger py-2 small mb-2", tags$strong(sprintf("Atlas %d: ", item$atlasId)), item$error))
        }
        overview <- circeOverview(item$json)
        validation <- validateCirceJson(item$json)
        listed <- function(label, values) {
          tags$div(
            class = "small", tags$span(class = "text-muted", sprintf("%s (%d): ", label, length(values))),
            if (length(values) == 0) tags$em("none") else paste(values, collapse = "; ")
          )
        }
        tags$div(
          class = "border rounded p-2 mb-2",
          tags$div(
            class = "d-flex justify-content-between align-items-start gap-2",
            tags$div(
              tags$strong(item$name), " ",
              tags$span(class = "badge text-bg-light border", sprintf("Atlas %d", item$atlasId)), " ",
              if (!is.null(atlasBaseUrl())) HTML(atlasLink(atlasBaseUrl(), "cohort", item$atlasId)),
              if (!validation$ok) tags$div(class = "small text-danger", validation$message)
            ),
            if (validation$ok) {
              tags$button(
                type = "button", class = "btn btn-sm btn-success text-nowrap",
                onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", session$ns("confirmAtlas"), i),
                icon("check"), " Add"
              )
            }
          ),
          if (nzchar(item$description)) tags$p(class = "small text-muted mb-1", style = "white-space: pre-wrap;", item$description),
          listed("Concept sets", overview$conceptSets),
          listed("Inclusion rules", overview$inclusionRules),
          tags$details(class = "small mt-1", tags$summary("Circe JSON"),
                       tags$pre(style = "max-height: 16em; overflow: auto;", prettyJson(item$json)))
        )
      })
      tagList(
        tags$p(class = "small mb-2", "Check that these are the cohort definitions you mean, then add them."),
        cards,
        if (length(found) > 1) {
          actionButton(session$ns("confirmAllAtlas"), sprintf("Add all %d", length(found)), icon = icon("check-double"),
                       class = "btn-sm btn-success")
        }
      )
    })

    confirmAtlas <- function(indexes) {
      lookups <- atlasLookups()
      for (i in indexes) {
        item <- lookups[[i]]
        if (is.null(item$error)) {
          addDefinition(item$name, item$json, "Atlas", item$atlasId)
        }
      }
      remaining <- lookups[-indexes]
      atlasLookups(remaining)
      if (length(remaining) == 0) {
        updateTextInput(session, "atlasIds", value = "")
      }
    }
    observeEvent(input$confirmAtlas, {
      i <- as.integer(input$confirmAtlas)
      if (length(i) == 1 && !is.na(i) && i >= 1 && i <= length(atlasLookups())) confirmAtlas(i)
    })
    observeEvent(input$confirmAllAtlas, {
      lookups <- atlasLookups()
      confirmAtlas(which(vapply(lookups, function(x) is.null(x$error), TRUE)))
    })

    output$definitionList <- renderUI({
      definitions <- userDefinitions()
      if (nrow(definitions) == 0) {
        return(tags$p(class = "small text-muted mb-0", "No cohort definitions added."))
      }
      tagList(
        tags$h6(sprintf("Added cohort definitions (%d)", nrow(definitions))),
        tags$ul(
          class = "list-group",
          lapply(seq_len(nrow(definitions)), function(i) {
            row <- definitions[i, ]
            tags$li(
              class = "list-group-item d-flex justify-content-between align-items-center py-1",
              tags$span(
                row$name, " ",
                tags$span(
                  class = "badge text-bg-light border fw-normal",
                  if (is.na(row$atlasId)) "Pasted" else sprintf("Atlas %d", row$atlasId)
                )
              ),
              tags$button(
                type = "button", class = "btn btn-sm btn-link text-danger", title = "Remove",
                onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", session$ns("removeDefinition"), row$key),
                icon("xmark")
              )
            )
          })
        )
      )
    })

    observeEvent(input$removeDefinition, {
      definitions <- userDefinitions()
      userDefinitions(definitions[definitions$key != input$removeDefinition, , drop = FALSE])
    })

    output$savedSummary <- renderUI({
      id <- savedPhenotypeId()
      row <- phenotypes()[phenotypes()$phenotypeId %in% id, , drop = FALSE]
      tags$div(
        class = "alert alert-success",
        tags$div(
          class = "d-flex justify-content-between align-items-start",
          tags$span(icon("circle-check"), " Saved ", tags$strong(if (nrow(row) == 1) row$phenotypeName else paste("phenotype", id)),
                    " from the refinement. It will be run as it is saved."),
          actionButton(session$ns("clearSaved"), "Use something else", class = "btn-sm btn-outline-secondary")
        ),
        if (nrow(row) == 1) tags$p(class = "small mt-2 mb-0", style = "white-space: pre-wrap;", row$clinicalDefinition)
      )
    })

    output$userNote <- renderUI({
      if (signedIn) tags$span(class = "text-muted small", paste("Requested as:", userName)) else
        tags$span(class = "text-danger small", "You are not logged in. Launching is disabled. ", loginButton(loginUrl, class = "btn btn-primary btn-sm ms-2"))
    })

    # The databases the data model knows (database_meta_data), which are the ones a run has been made against before.
    databases <- reactive({
      requestsVersion()
      tryCatch(
        withConnection(connectionPool, function(connection) getDatabases(connection, databaseSchema)),
        error = function(e) {
          logEvent("databases could not be read: ", conditionMessage(e))
          NULL
        }
      )
    })

    observe({
      data <- req(databases())
      shinyWidgets::updatePickerInput(
        session, "databases",
        choices = stats::setNames(data$databaseId, sprintf("%s - %s", data$databaseLabel, data$cdmSourceName)),
        selected = isolate(input$databases)
      )
    })

    output$databasesNote <- renderUI({
      if (is.null(databases()) || nrow(databases()) == 0) {
        tags$div(
          class = "alert alert-info py-2 mb-0",
          "No databases are recorded in the data model yet (database_meta_data is empty or could not be read)."
        )
      }
    })

    phenotypeChoices <- reactive({
      data <- phenotypes()
      data <- data[order(data$phenotypeName), , drop = FALSE]
      c("Choose a phenotype" = "", stats::setNames(as.character(data$phenotypeId), data$phenotypeName))
    })
    observe({
      shinyWidgets::updatePickerInput(session, "phenotype", choices = phenotypeChoices(), selected = isolate(input$phenotype))
    })

    selectedPhenotypeId <- reactive({
      id <- suppressWarnings(as.integer(input$phenotype))
      if (length(id) == 1 && !is.na(id) && id %in% phenotypes()$phenotypeId) id else NA_integer_
    })

    output$phenotypeSummary <- renderUI({
      id <- selectedPhenotypeId()
      if (is.na(id)) return(NULL)
      row <- phenotypes()[phenotypes()$phenotypeId == id, , drop = FALSE]
      tags$div(
        class = "small",
        tags$p(class = "mb-1 text-muted", sprintf("Status: %s", row$status)),
        tags$p(class = "mb-0", style = "white-space: pre-wrap;", row$clinicalDefinition)
      )
    })

    output$similarNames <- renderUI({
      name <- trimws(input$name)
      if (!nzchar(name)) return(NULL)
      existing <- phenotypes()$phenotypeName
      if (phenotypeNameExists(name, existing)) {
        return(tags$p(class = "text-danger small", "A phenotype with this name already exists."))
      }
      similar <- findSimilarNames(name, existing)
      if (length(similar) > 0) {
        tags$p(class = "text-warning small", "Similar existing names: ", paste(similar, collapse = ", "))
      }
    })

    requests <- reactive({
      requestsVersion()
      tryCatch(
        withConnection(connectionPool, function(connection) getRunRequests(connection, databaseSchema)),
        error = function(e) {
          logEvent("run requests could not be read: ", conditionMessage(e))
          emptyRunRequests()
        }
      )
    })

    # A phenotype that already has a request waiting, or a run in progress, should not get another.
    hasActiveRun <- reactive({
      id <- selectedPhenotypeId()
      if (is.na(id) || !identical(input$intent, "RERUN")) return(FALSE)
      waiting <- any(requests()$phenotypeId == id & requests()$status == "REQUESTED")
      running <- tryCatch(
        withConnection(connectionPool, function(connection) {
          runs <- getRuns(connection, databaseSchema)
          any(runs$phenotypeId == id & isActiveRun(runs$status))
        }),
        error = function(e) FALSE
      )
      waiting || running
    })

    # The phenotype this launch is about: the chosen one for a re-run, the saved one for a refined new phenotype.
    launchPhenotypeId <- reactive({
      if (identical(input$intent, "NEW_PHENOTYPE")) savedPhenotypeId() else selectedPhenotypeId()
    })

    checklist <- reactive({
      launchChecklist(
        intent = input$intent, name = input$name, description = input$description, phenotypeId = launchPhenotypeId(),
        databaseIds = input$databases, existingNames = phenotypes()$phenotypeName,
        hasActiveRun = hasActiveRun(), signedIn = signedIn
      )
    })

    # NULL (nothing ticked, or the box not drawn yet) is "neither", which the form describes as evaluate only.
    selectedCohortCreation <- reactive(if (is.null(input$cohortCreation)) character(0) else input$cohortCreation)

    output$summary <- renderUI({
      checks <- checklist()
      steps <- tags$ol(
        class = "small mb-0 ps-3",
        lapply(launchSummarySteps(selectedCohortCreation()), function(step) {
          if (identical(step, launchUserDefinitionStep)) {
            tags$li(class = "text-muted", step, tags$span(class = "badge text-bg-secondary ms-1", "not supported yet"))
          } else {
            tags$li(step)
          }
        })
      )
      setting <- function(label, value) {
        tags$tr(tags$td(class = "text-muted pe-3", label), tags$td(if (is.na(value)) tags$em("Backend default") else value))
      }
      what <- if (identical(input$intent, "RERUN") || !is.na(savedPhenotypeId())) {
        id <- launchPhenotypeId()
        if (is.na(id)) NA_character_ else phenotypes()$phenotypeName[match(id, phenotypes()$phenotypeId)]
      } else {
        blankToNa(input$name)
      }
      tagList(
        tags$ul(
          class = "list-unstyled mb-3",
          lapply(seq_len(nrow(checks)), function(i) {
            tags$li(
              if (checks$ok[i]) icon("circle-check", class = "text-success") else icon("circle", class = "text-muted"),
              " ", checks$item[i],
              if (!checks$ok[i] && nzchar(checks$detail[i])) tags$div(class = "small text-muted ms-4", checks$detail[i])
            )
          })
        ),
        tags$table(
          class = "small mb-3",
          tags$tbody(
            setting("Phenotype", what),
            setting("Databases", if (length(input$databases) == 0) NA_character_ else paste(databases()$databaseLabel[match(as.integer(input$databases), databases()$databaseId)], collapse = ", ")),
            setting("Cohort creation", if (length(selectedCohortCreation()) == 0) "None (evaluate only)" else
              paste(names(launchCohortCreationChoices)[match(selectedCohortCreation(), launchCohortCreationChoices)], collapse = ", "))
          )
        ),
        if (hasCohortDefinition()) {
          count <- nrow(userDefinitions())
          tags$div(
            class = "alert alert-warning py-2 small",
            sprintf(
              "%d cohort definition%s added, but not sent: the backend does not support them yet.",
              count, if (count == 1) " is" else "s are"
            )
          )
        },
        tags$h6("Pipeline steps"),
        steps,
        tags$p(class = "small text-muted mt-2", "Steps whose results already exist are reused by the backend.")
      )
    })

    output$launchButton <- renderUI({
      ready <- all(checklist()$ok)
      actionButton(
        session$ns("launch"), "Launch", icon = icon("rocket"), class = "btn-success",
        disabled = if (ready) NULL else NA
      )
    })

    observeEvent(input$launch, {
      if (!all(checklist()$ok)) {
        return(invisible(NULL))
      }
      outcome <- tryCatch(
        withConnection(connectionPool, function(connection) {
          submitRunRequest(
            connection, databaseSchema,
            intent = input$intent, phenotypeId = launchPhenotypeId(), name = input$name, description = input$description,
            databaseIds = input$databases, requestedBy = userName,
            cohortCreation = selectedCohortCreation()
          )
        }),
        error = function(e) {
          showNotification(paste("Unable to launch:", conditionMessage(e)), type = "error", duration = NULL)
          NULL
        }
      )
      if (is.null(outcome)) {
        return(invisible(NULL))
      }
      showNotification("Launch requested. The backend will pick it up shortly.", type = "message")
      if (identical(input$intent, "NEW_PHENOTYPE")) {
        savedPhenotypeId(NA_integer_)
        updateTextInput(session, "name", value = "")
        updateTextAreaInput(session, "description", value = "")
      }
      requestsVersion(requestsVersion() + 1)
      refreshPhenotypes()
    })

    observeEvent(input$refreshRequests, requestsVersion(requestsVersion() + 1))

    output$requests <- DT::renderDT({
      data <- requests()
      if (isTRUE(input$onlyMine) && signedIn) {
        data <- data[data$requestedBy == userName, , drop = FALSE]
      }
      filterableTable(
        data.frame(
          Requested = formatTimestamp(data$timeRequested),
          By = htmltools::htmlEscape(data$requestedBy),
          Type = ifelse(data$requestType == "NEW_PHENOTYPE", "New phenotype", "Re-run"),
          Phenotype = entityLink("phenotype", data$phenotypeId, data$phenotypeName),
          Databases = htmltools::htmlEscape(requestDatabaseLabels(data$databaseIds, databases())),
          Status = requestStatusLabel(data$status, data$runStatus),
          Message = htmltools::htmlEscape(ifelse(is.na(data$message), "", data$message)),
          check.names = FALSE
        ),
        escape = FALSE,
        rownames = FALSE,
        selection = "none",
        options = list(
          pageLength = 10,
          order = list(list(0, "desc")),
          language = list(emptyTable = "No launches yet.")
        )
      )
    })
  })
}
