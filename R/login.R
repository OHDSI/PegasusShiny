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

# Logging in for anonymous visitors. The app does not authenticate anyone itself: on Posit Connect the user comes from
# session$user, so "logging in" means sending the browser to Connect's login page and back. That is a full page load, which
# ends the Shiny session, so a refined definition is first stashed in the browser's localStorage (nothing is sent to the
# server) and restored after the user returns signed in.

# PEGASUS_LOGIN_URL is the address of the login page. "{returnTo}" in it is replaced with the URL-encoded address of the
# app (without query string), for example https://connect.example.org/__login__/?returnto={returnTo}. NULL when unset,
# which hides the login buttons.
getLoginUrl <- function() {
  url <- trimws(Sys.getenv("PEGASUS_LOGIN_URL"))
  if (nzchar(url)) url else NULL
}

# A stored draft is usable when it is a list with a definition that has text in it.
isValidDraft <- function(draft) {
  is.list(draft) && is.character(draft$definition) && length(draft$definition) == 1 && nzchar(trimws(draft$definition))
}

# The draft's name, or "" when it has none.
draftName <- function(draft) {
  if (is.list(draft) && is.character(draft$name) && length(draft$name) == 1) cleanPhenotypeName(draft$name) else ""
}

# A button that stashes the draft in the named inputs (if given) and goes to the login page. The ids are the full DOM ids,
# so pass them through ns().
loginButton <- function(loginUrl, label = "Log in", nameId = NULL, definitionId = NULL, class = "btn btn-primary btn-sm") {
  if (is.null(loginUrl)) {
    return(NULL)
  }
  tags$button(
    type = "button",
    class = class,
    `data-login-url` = loginUrl,
    `data-name-id` = nameId,
    `data-definition-id` = definitionId,
    onclick = "pegasusLogin(this)",
    icon("right-to-bracket"), " ", label
  )
}

loginScript <- "
var pegasusDraftKey = 'pegasusDraft';
var pegasusDraftMaxAgeMs = 24 * 60 * 60 * 1000;
function pegasusLogin(button) {
  var nameElement = button.dataset.nameId ? document.getElementById(button.dataset.nameId) : null;
  var definitionElement = button.dataset.definitionId ? document.getElementById(button.dataset.definitionId) : null;
  if (definitionElement && definitionElement.value.trim()) {
    try {
      localStorage.setItem(pegasusDraftKey, JSON.stringify({
        name: nameElement ? nameElement.value : '',
        definition: definitionElement.value,
        savedAt: Date.now()
      }));
    } catch (e) {}
  }
  var returnTo = window.location.origin + window.location.pathname;
  window.location.href = button.dataset.loginUrl.split('{returnTo}').join(encodeURIComponent(returnTo));
}
if (window.jQuery) {
  jQuery(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('pegasusClearDraft', function(message) {
      try { localStorage.removeItem(pegasusDraftKey); } catch (e) {}
    });
    try {
      var raw = localStorage.getItem(pegasusDraftKey);
      if (!raw) { return; }
      var draft = JSON.parse(raw);
      if (!draft || !draft.savedAt || Date.now() - draft.savedAt > pegasusDraftMaxAgeMs) {
        localStorage.removeItem(pegasusDraftKey);
        return;
      }
      Shiny.setInputValue('pegasusStoredDraft', draft, {priority: 'event'});
    } catch (e) {}
  });
}"

loginHead <- function() {
  htmltools::tags$script(htmltools::HTML(loginScript))
}
