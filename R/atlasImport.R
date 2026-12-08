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

# Importing cohort definitions from Atlas, and the list of cohort definitions a user has entered on the Run Pegasus tab
# (pasted or imported). Atlas definitions are read from its WebAPI: GET {webApi}/cohortdefinition/{id}.

# The WebAPI address. PEGASUS_WEBAPI_URL wins; without it the address is worked out from the Atlas web UI address in
# atlas_instance, on the usual layout where https://host/atlas is served by https://host/WebAPI. NULL when neither is known.
webApiUrl <- function(atlasBaseUrl = NULL, configured = Sys.getenv("PEGASUS_WEBAPI_URL")) {
  if (!is.null(configured) && length(configured) == 1 && !is.na(configured) && nzchar(trimws(configured))) {
    return(sub("/+$", "", trimws(configured)))
  }
  if (is.null(atlasBaseUrl) || is.na(atlasBaseUrl) || !nzchar(atlasBaseUrl)) {
    return(NULL)
  }
  base <- sub("/+$", "", sub("/#.*$", "", trimws(atlasBaseUrl)))
  if (grepl("/atlas$", base, ignore.case = TRUE)) {
    sub("/atlas$", "/WebAPI", base, ignore.case = TRUE)
  } else {
    paste0(base, "/WebAPI")
  }
}

# Atlas cohort ids typed as "123", "123, 456" or "123 456"; also takes the URL of an Atlas cohort definition page.
# Returns the distinct ids in the order given, and the parts that are not ids.
parseAtlasIds <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(list(ids = integer(0), invalid = character(0)))
  }
  text <- gsub("[^,;[:space:]]*cohortdefinition/([0-9]+)[^,;[:space:]]*", "\\1", text, ignore.case = TRUE)
  parts <- strsplit(trimws(text), "[,;[:space:]]+")[[1]]
  parts <- parts[nzchar(parts)]
  isId <- grepl("^[0-9]+$", parts) & suppressWarnings(as.numeric(parts)) > 0
  list(ids = unique(as.integer(parts[isId])), invalid = parts[!isId])
}

# The parts of a WebAPI cohort definition response that the app uses. Older WebAPI versions give the expression as an
# object, newer ones as a JSON string.
parseAtlasCohortResponse <- function(body, id = NA_integer_) {
  expression <- body$expression
  if (is.null(expression)) {
    stop("The response has no cohort expression.")
  }
  json <- if (is.character(expression)) {
    expression
  } else {
    as.character(jsonlite::toJSON(expression, auto_unbox = TRUE, null = "null", digits = NA))
  }
  text <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) "" else as.character(x[1])
  list(
    atlasId = if (is.null(body$id)) as.integer(id) else as.integer(body$id),
    name = text(body$name),
    description = text(body$description),
    json = json
  )
}

# Reads one cohort definition from the WebAPI. A token (PEGASUS_WEBAPI_TOKEN) is sent as a bearer token for a secured
# WebAPI. Errors say what went wrong in words a user can act on.
fetchAtlasCohortDefinition <- function(baseUrl, atlasId, token = Sys.getenv("PEGASUS_WEBAPI_TOKEN"), timeoutSeconds = 30) {
  request <- httr2::request(sprintf("%s/cohortdefinition/%d", baseUrl, as.integer(atlasId)))
  request <- httr2::req_timeout(request, timeoutSeconds)
  request <- httr2::req_error(request, is_error = function(response) FALSE)
  if (!is.null(token) && nzchar(token)) {
    request <- httr2::req_auth_bearer_token(request, token)
  }
  response <- tryCatch(
    httr2::req_perform(request),
    error = function(e) stop("Atlas could not be reached (", conditionMessage(e), ").", call. = FALSE)
  )
  status <- httr2::resp_status(response)
  if (status == 404 || status == 204) {
    stop(sprintf("Atlas has no cohort definition %d.", as.integer(atlasId)), call. = FALSE)
  }
  if (status %in% c(401, 403)) {
    stop("Atlas refused the request (not authorized). A secured Atlas needs PEGASUS_WEBAPI_TOKEN.", call. = FALSE)
  }
  if (status >= 400) {
    stop(sprintf("Atlas answered with HTTP status %d.", status), call. = FALSE)
  }
  body <- tryCatch(
    httr2::resp_body_json(response, simplifyVector = FALSE),
    error = function(e) stop("Atlas did not answer with JSON. Is the WebAPI address right?", call. = FALSE)
  )
  parseAtlasCohortResponse(body, atlasId)
}

# What a cohort definition contains, for the preview a user checks before adding it.
circeOverview <- function(json) {
  parsed <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(parsed)) {
    return(list(conceptSets = character(0), inclusionRules = character(0), primaryCriteria = 0L))
  }
  itemNames <- function(items) {
    if (!is.list(items)) return(character(0))
    vapply(items, function(x) if (is.null(x$name)) "(unnamed)" else as.character(x$name), "", USE.NAMES = FALSE)
  }
  list(
    conceptSets = itemNames(parsed$ConceptSets),
    inclusionRules = itemNames(parsed$InclusionRules),
    primaryCriteria = length(parsed$PrimaryCriteria$CriteriaList)
  )
}

# The cohort definitions entered on the Run Pegasus tab, one row each. key identifies a row for removal.
emptyUserCohortDefinitions <- function() {
  data.frame(
    key = character(0), name = character(0), source = character(0), atlasId = integer(0), json = character(0),
    stringsAsFactors = FALSE
  )
}

# Adds a definition unless the same one (same JSON once canonicalised) is in the list already. Returns the list, with
# attribute "duplicate" set to TRUE when nothing was added. Fails on JSON that is not a Circe cohort definition.
addUserCohortDefinition <- function(definitions, name, json, source = c("Pasted", "Atlas"), atlasId = NA_integer_) {
  source <- match.arg(source)
  validation <- validateCirceJson(json)
  if (!validation$ok) {
    stop(validation$message, call. = FALSE)
  }
  name <- trimws(if (is.null(name)) "" else name)
  if (!nzchar(name)) {
    name <- if (is.na(atlasId)) sprintf("Cohort definition %d", nrow(definitions) + 1) else sprintf("Atlas cohort %d", atlasId)
  }
  canonical <- vapply(definitions$json, function(x) {
    result <- validateCirceJson(x)$canonical
    if (is.null(result)) "" else result
  }, "", USE.NAMES = FALSE)
  if (validation$canonical %in% canonical) {
    attr(definitions, "duplicate") <- TRUE
    return(definitions)
  }
  row <- data.frame(
    key = paste0("def", if (nrow(definitions) == 0) 1L else max(as.integer(sub("^def", "", definitions$key))) + 1L),
    name = name, source = source, atlasId = as.integer(atlasId), json = json, stringsAsFactors = FALSE
  )
  result <- rbind(definitions, row)
  attr(result, "duplicate") <- FALSE
  result
}
