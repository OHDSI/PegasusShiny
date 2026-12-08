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

# The WebAPI address. PEGASUS_WEBAPI_URL wins; without it the address is guessed from the Atlas web UI address in
# atlas_instance, on the usual layout where https://host/atlas is served by https://host/WebAPI. NULL when neither is
# known. resolveWebApi below does better when Atlas can be reached: it reads the address from Atlas's own configuration.
webApiUrl <- function(atlasBaseUrl = NULL, configured = Sys.getenv("PEGASUS_WEBAPI_URL")) {
  candidates <- webApiCandidates(atlasBaseUrl, configured)
  if (length(candidates) == 0) NULL else candidates[1]
}

isBlank <- function(x) is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(trimws(x[1]))

# The Atlas web UI address without its page (#/...) and trailing slashes.
atlasRoot <- function(atlasBaseUrl) {
  sub("/+$", "", sub("#.*$", "", trimws(atlasBaseUrl)))
}

urlOrigin <- function(url) {
  sub("^([A-Za-z]+://[^/?#]+).*$", "\\1", url)
}

# The WebAPI address that Atlas's js/config-local.js names, worked out the way Atlas does in the browser: quoted text
# is taken as it is, and the usual browser values (baseUrl, window.location.origin, ...) stand for the Atlas address.
# NULL when the file names none, or builds it from something that cannot be worked out here.
parseAtlasConfigApiUrl <- function(configJs, atlasBaseUrl) {
  if (isBlank(configJs)) {
    return(NULL)
  }
  lines <- strsplit(configJs, "\n")[[1]]
  text <- paste(sub("^\\s*//.*$", "", lines), collapse = "\n")
  origin <- urlOrigin(atlasRoot(atlasBaseUrl))
  expressions <- c(
    regmatches(text, regexpr("api\\s*=\\s*\\{[^}]*?\\burl\\s*:\\s*[^,}\\n]+", text, perl = TRUE)),
    regmatches(text, regexpr("webAPIRoot\\s*=\\s*[^;\\n]+", text, perl = TRUE))
  )
  for (expression in expressions) {
    value <- sub("(?s)^.*?(\\burl\\s*:|webAPIRoot\\s*=)\\s*", "", expression, perl = TRUE)
    parts <- trimws(strsplit(value, "+", fixed = TRUE)[[1]])
    known <- c(
      "baseUrl" = origin, "window.location.origin" = origin,
      "getUrl.protocol" = sub("//.*$", "", origin), "window.location.protocol" = sub("//.*$", "", origin),
      "getUrl.host" = sub("^.*//", "", origin), "window.location.host" = sub("^.*//", "", origin)
    )
    pieces <- vapply(parts, function(part) {
      if (grepl("^(['\"`]).*\\1$", part)) substr(part, 2, nchar(part) - 1) else if (part %in% names(known)) known[[part]] else NA_character_
    }, "", USE.NAMES = FALSE)
    if (length(pieces) > 0 && !anyNA(pieces)) {
      url <- paste(pieces, collapse = "")
      if (grepl("^/", url)) {
        url <- paste0(origin, url)
      }
      if (grepl("^https?://", url)) {
        return(sub("/+$", "", url))
      }
    }
  }
  NULL
}

# The addresses to try, most likely first, without repeats: the configured one, then the guesses from the Atlas address.
webApiCandidates <- function(atlasBaseUrl = NULL, configured = Sys.getenv("PEGASUS_WEBAPI_URL"), discovered = NULL) {
  candidates <- character(0)
  if (!isBlank(configured)) {
    candidates <- sub("/+$", "", trimws(configured))
  }
  if (!is.null(discovered)) {
    candidates <- c(candidates, discovered)
  }
  if (!isBlank(atlasBaseUrl)) {
    root <- atlasRoot(atlasBaseUrl)
    sibling <- if (grepl("/atlas[0-9]*$", root, ignore.case = TRUE)) sub("/atlas[0-9]*$", "/WebAPI", root, ignore.case = TRUE)
    candidates <- c(candidates, sibling, paste0(urlOrigin(root), "/WebAPI"), paste0(root, "/WebAPI"))
  }
  unique(candidates)
}

webApiRequest <- function(url, token = Sys.getenv("PEGASUS_WEBAPI_TOKEN"), timeoutSeconds = 30) {
  request <- httr2::request(url)
  request <- httr2::req_headers(request, Accept = "application/json")
  request <- httr2::req_timeout(request, timeoutSeconds)
  request <- httr2::req_error(request, is_error = function(response) FALSE)
  if (!isBlank(token)) {
    request <- httr2::req_auth_bearer_token(request, token)
  }
  request
}

# The WebAPI version at an address, or NULL when there is no WebAPI there. {webApi}/info needs no sign-in.
probeWebApi <- function(baseUrl, timeoutSeconds = 10) {
  tryCatch({
    response <- httr2::req_perform(webApiRequest(paste0(baseUrl, "/info"), timeoutSeconds = timeoutSeconds))
    if (httr2::resp_status(response) != 200) return(NULL)
    body <- httr2::resp_body_json(response, simplifyVector = TRUE)
    if (is.null(body$version)) NULL else as.character(body$version)
  }, error = function(e) NULL)
}

fetchText <- function(url, timeoutSeconds = 10) {
  tryCatch({
    response <- httr2::req_perform(httr2::req_error(httr2::req_timeout(httr2::request(url), timeoutSeconds),
                                                    is_error = function(response) FALSE))
    if (httr2::resp_status(response) == 200) httr2::resp_body_string(response) else NULL
  }, error = function(e) NULL)
}

# Finds the WebAPI: the configured address, the one Atlas's configuration names, then the usual layouts, each checked
# by asking for its version. Returns list(url, version, tried); url is NULL when no WebAPI was found, and tried lists
# the addresses that were checked. probe and readText are there for the tests.
resolveWebApi <- function(atlasBaseUrl = NULL, configured = Sys.getenv("PEGASUS_WEBAPI_URL"),
                          probe = probeWebApi, readText = fetchText) {
  discovered <- if (!isBlank(atlasBaseUrl)) {
    parseAtlasConfigApiUrl(readText(paste0(atlasRoot(atlasBaseUrl), "/js/config-local.js")), atlasBaseUrl)
  }
  candidates <- webApiCandidates(atlasBaseUrl, configured, discovered)
  for (candidate in candidates) {
    version <- probe(candidate)
    if (!is.null(version)) {
      return(list(url = candidate, version = version, tried = candidates))
    }
  }
  list(url = NULL, version = NULL, tried = candidates)
}

# Resolved addresses are kept for the life of the app process, so the lookup is done once and not by every session.
webApiCache <- new.env(parent = emptyenv())

cachedResolveWebApi <- function(atlasBaseUrl, configured = Sys.getenv("PEGASUS_WEBAPI_URL"), refresh = FALSE) {
  key <- paste(if (isBlank(atlasBaseUrl)) "" else atlasBaseUrl, configured, sep = "\r")
  if (!refresh && exists(key, envir = webApiCache, inherits = FALSE)) {
    return(get(key, envir = webApiCache))
  }
  result <- resolveWebApi(atlasBaseUrl, configured)
  if (!is.null(result$url)) {
    assign(key, result, envir = webApiCache)
  }
  result
}

# The cohort id in an Atlas or WebAPI link, NA when there is none to be sure of. Takes the number after a cohort
# definition segment in any of its spellings (#/cohortdefinition/123/definition, Atlas 3's #/cohorts/123,
# /cohort-definitions/123, /WebAPI/cohortdefinition/123), then an id= query parameter, then the only number in the link's path.
atlasIdFromLink <- function(link) {
  link <- tryCatch(utils::URLdecode(link), error = function(e) link)
  path <- sub("^[A-Za-z][A-Za-z0-9+.-]*://[^/#?]*", "", link)
  segment <- regmatches(path, regexec("/cohort(s|[_-]?definitions?)/+([0-9]+)", path, ignore.case = TRUE))[[1]]
  if (length(segment) == 3) {
    return(as.integer(segment[3]))
  }
  query <- regmatches(path, regexec("[?&](cohort[_-]?(definition[_-]?)?)?id=([0-9]+)", path, ignore.case = TRUE))[[1]]
  if (length(query) == 4) {
    return(as.integer(query[4]))
  }
  numbers <- regmatches(path, gregexpr("(?<=/)[0-9]+(?=/|$|\\?)", path, perl = TRUE))[[1]]
  if (length(unique(numbers)) == 1) as.integer(numbers[1]) else NA_integer_
}

# Atlas cohort ids typed as "123", "123, 456" or "123 456", or as links to Atlas cohort definition pages (several can
# be mixed). Returns the distinct ids in the order given, the parts that are neither an id nor a link with one, and the
# addresses (scheme and host) of the links, which say which Atlas they came from.
parseAtlasIds <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(list(ids = integer(0), invalid = character(0), hosts = character(0)))
  }
  # Zero-width and non-breaking spaces come along when links are copied from chat apps and documents.
  text <- gsub("[\u200B\u200C\u200D\uFEFF]", "", text, perl = TRUE)
  text <- gsub("\u00A0", " ", text, fixed = TRUE)
  parts <- strsplit(trimws(text), "[,;[:space:]]+")[[1]]
  parts <- gsub("^[<(\\[\"']+|[>)\\]\"'.]+$", "", parts[nzchar(parts)], perl = TRUE)
  parts <- parts[nzchar(parts)]
  ids <- vapply(parts, function(part) {
    if (grepl("^[0-9]+$", part)) {
      id <- suppressWarnings(as.integer(part))
      if (!is.na(id) && id > 0) id else NA_integer_
    } else if (grepl("/", part, fixed = TRUE)) {
      atlasIdFromLink(part)
    } else {
      NA_integer_
    }
  }, 1L, USE.NAMES = FALSE)
  links <- parts[grepl("^[A-Za-z]+://", parts)]
  list(ids = unique(ids[!is.na(ids)]), invalid = parts[is.na(ids)], hosts = unique(tolower(urlOrigin(links))))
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
# WebAPI. Errors say what went wrong, with the address asked, in words a user can act on.
fetchAtlasCohortDefinition <- function(baseUrl, atlasId, token = Sys.getenv("PEGASUS_WEBAPI_TOKEN"), timeoutSeconds = 30) {
  url <- sprintf("%s/cohortdefinition/%d", baseUrl, as.integer(atlasId))
  response <- tryCatch(
    httr2::req_perform(webApiRequest(url, token, timeoutSeconds)),
    error = function(e) stop("Atlas could not be reached at ", url, " (", conditionMessage(e), ").", call. = FALSE)
  )
  status <- httr2::resp_status(response)
  # WebAPI explains a missing definition in a JSON message; anything else at a 404 means the address is not a WebAPI.
  webApiMessage <- tryCatch({
    body <- httr2::resp_body_json(response, simplifyVector = FALSE)
    message <- body$payload$message
    if (is.null(message)) body$message else message
  }, error = function(e) NULL)
  if (status == 204 || (status == 404 && !is.null(webApiMessage))) {
    stop(sprintf("Atlas has no cohort definition %d.", as.integer(atlasId)), call. = FALSE)
  }
  if (status == 404) {
    stop(sprintf("Nothing was found at %s (HTTP 404), so this is probably not the WebAPI address. Set PEGASUS_WEBAPI_URL.", url),
         call. = FALSE)
  }
  if (status %in% c(401, 403)) {
    stop(sprintf("Atlas refused the request for %d (HTTP %d, not authorized). A secured Atlas needs PEGASUS_WEBAPI_TOKEN, ",
                 as.integer(atlasId), status),
         "and the token's user needs read access to the cohort definition.", call. = FALSE)
  }
  if (status >= 400) {
    stop(sprintf("Atlas answered %s with HTTP status %d%s.", url, status,
                 if (is.null(webApiMessage)) "" else paste0(": ", webApiMessage)), call. = FALSE)
  }
  body <- tryCatch(
    httr2::resp_body_json(response, simplifyVector = FALSE),
    error = function(e) {
      stop("The answer from ", url, " is not JSON (a sign-in page?). Check PEGASUS_WEBAPI_URL and PEGASUS_WEBAPI_TOKEN.",
           call. = FALSE)
    }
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
