# Submits Pegasus run requests for draft phenotypes that have never been run, the same requests the Run Pegasus tab
# writes to pegasus_run_request. The backend poller picks them up from there.
#
# Usage, from the project root (reads the same PEGASUS_* environment variables as the app, e.g. from .Renviron):
#   Rscript scripts/SubmitDraftRuns.R                      # dry run: lists what would be submitted
#   Rscript scripts/SubmitDraftRuns.R --submit             # submits
#   Rscript scripts/SubmitDraftRuns.R --submit --databases=1,2 --approaches=templates --by=jane --limit=5
#
# Options:
#   --submit              actually insert the requests (without it nothing is written)
#   --databases=1,2,...   database_meta_data ids to run on (default: all databases)
#   --approaches=a,b      cohort creation approaches: templates, monoflow (default: both)
#   --by=NAME             requested_by (default: "draft-submit-script")
#   --limit=N             submit at most N phenotypes (default: all)
#   --ids=1,2,...         only these phenotype ids (still have to be draft and valid)
#   --include-requested   also include drafts that already have a request (default: skipped), never ones with a run

args <- commandArgs(trailingOnly = TRUE)
option <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit) == 0) default else sub(paste0("^--", name, "="), "", hit[1])
}
splitInts <- function(x) if (is.null(x)) NULL else as.integer(strsplit(x, ",")[[1]])

submit <- "--submit" %in% args
includeRequested <- "--include-requested" %in% args
requestedBy <- option("by", "draft-submit-script")
limit <- option("limit")
onlyIds <- splitInts(option("ids"))

for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(file, local = FALSE)
}
config <- loadConfig()
ensureJdbcDriver(config$dbms)
connection <- DatabaseConnector::connect(config$connectionDetails)
on.exit(DatabaseConnector::disconnect(connection), add = TRUE)
schema <- config$databaseSchema

databases <- getDatabases(connection, schema)
databaseIds <- splitInts(option("databases"))
if (is.null(databaseIds)) databaseIds <- databases$databaseId
unknown <- setdiff(databaseIds, databases$databaseId)
if (length(unknown) > 0) stop("Unknown database ids: ", paste(unknown, collapse = ", "))

approaches <- option("approaches")
approaches <- if (is.null(approaches)) unname(launchCohortCreationChoices) else strsplit(approaches, ",")[[1]]
bad <- setdiff(approaches, unname(launchCohortCreationChoices))
if (length(bad) > 0) stop("Unknown approaches: ", paste(bad, collapse = ", "))

requestedClause <- if (includeRequested) "" else
  "AND NOT EXISTS (SELECT 1 FROM @database_schema.pegasus_run_request q WHERE q.phenotype_id = p.phenotype_id)"
drafts <- queryPegasus(connection, schema, paste(
  "SELECT p.phenotype_id, p.phenotype_name
   FROM @database_schema.phenotype p
   WHERE p.draft = 1 AND p.valid = 1
     AND NOT EXISTS (SELECT 1 FROM @database_schema.pegasus_run r WHERE r.phenotype_id = p.phenotype_id)",
  requestedClause, "ORDER BY p.phenotype_id;"
))
if (!is.null(onlyIds)) drafts <- drafts[drafts$phenotypeId %in% onlyIds, , drop = FALSE]
if (!is.null(limit)) drafts <- head(drafts, as.integer(limit))

message(sprintf("%d draft phenotype(s) to submit on database(s) %s with approaches %s:",
                nrow(drafts), paste(databaseIds, collapse = ", "), paste(approaches, collapse = ", ")))
for (i in seq_len(nrow(drafts))) message(sprintf("  %d  %s", drafts$phenotypeId[i], drafts$phenotypeName[i]))

if (!submit) {
  message("Dry run: nothing written. Add --submit to submit these.")
  quit(status = 0)
}

for (i in seq_len(nrow(drafts))) {
  outcome <- tryCatch(
    submitRunRequest(connection, schema, intent = "NEW_PHENOTYPE", phenotypeId = drafts$phenotypeId[i],
                     databaseIds = databaseIds, requestedBy = requestedBy, cohortCreation = approaches),
    error = function(e) {
      message(sprintf("  FAILED %d: %s", drafts$phenotypeId[i], conditionMessage(e)))
      NULL
    }
  )
  if (!is.null(outcome)) {
    message(sprintf("  submitted phenotype %d as request %d", outcome$phenotypeId, outcome$runRequestId))
  }
}
