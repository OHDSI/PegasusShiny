atlasCohortJson <- function() {
  '{"ConceptSets":[{"id":0,"name":"Asthma","expression":{"items":[]}}],"PrimaryCriteria":{"CriteriaList":[{}]},"InclusionRules":[{"name":"Age 18+"}]}'
}

test_that("webApiUrl prefers the configured address and otherwise derives it from Atlas", {
  expect_equal(webApiUrl("https://host/atlas", configured = "https://api.example/WebAPI/"), "https://api.example/WebAPI")
  expect_equal(webApiUrl("https://host/atlas/", configured = ""), "https://host/WebAPI")
  expect_equal(webApiUrl("https://host/atlas/#/home", configured = ""), "https://host/WebAPI")
  expect_equal(webApiUrl("https://host", configured = ""), "https://host/WebAPI")
  expect_equal(webApiUrl("https://host/atlas3/#/cohorts/1", configured = ""), "https://host/WebAPI")
  expect_null(webApiUrl(NULL, configured = ""))
})

test_that("parseAtlasConfigApiUrl reads the WebAPI address from Atlas's configuration", {
  relative <- "var getUrl = window.location;
    var baseUrl = getUrl.protocol + \"//\" + getUrl.host;
    // configLocal.api = { url: 'http://old/WebAPI/' };
    configLocal.api = {
      name: \"Demo\",
      url: baseUrl + '/WebAPI/'
    };"
  expect_equal(parseAtlasConfigApiUrl(relative, "https://atlas.example/#/home"), "https://atlas.example/WebAPI")
  absolute <- "configLocal.api = { name: 'X', url: 'https://api.example/WebAPI/' };"
  expect_equal(parseAtlasConfigApiUrl(absolute, "https://atlas.example"), "https://api.example/WebAPI")
  rootOnly <- "configLocal.webAPIRoot = '/ohdsi/WebAPI/';"
  expect_equal(parseAtlasConfigApiUrl(rootOnly, "https://host/atlas"), "https://host/ohdsi/WebAPI")
  expect_null(parseAtlasConfigApiUrl("configLocal.api = { url: someFunction() };", "https://host"))
  expect_null(parseAtlasConfigApiUrl(NULL, "https://host"))
})

test_that("resolveWebApi tries the configured, discovered and guessed addresses in turn", {
  probe <- function(url) if (url == "https://host/WebAPI") "2.14.0" else NULL
  noConfig <- function(url) NULL
  found <- resolveWebApi("https://host/atlas/#/home", configured = "", probe = probe, readText = noConfig)
  expect_equal(found$url, "https://host/WebAPI")
  expect_equal(found$version, "2.14.0")

  discovered <- resolveWebApi(
    "https://atlas.example/", configured = "",
    probe = function(url) if (url == "https://api.example/WebAPI") "2.13" else NULL,
    readText = function(url) "configLocal.api = { url: 'https://api.example/WebAPI/' };"
  )
  expect_equal(discovered$url, "https://api.example/WebAPI")

  missing <- resolveWebApi("https://nowhere/atlas", configured = "", probe = function(url) NULL, readText = noConfig)
  expect_null(missing$url)
  expect_true("https://nowhere/WebAPI" %in% missing$tried)
})

test_that("parseAtlasIds reads lists of ids and Atlas links", {
  expect_equal(parseAtlasIds("12, 34 34;56")$ids, c(12L, 34L, 56L))
  expect_equal(parseAtlasIds("https://host/atlas/#/cohortdefinition/789/definition")$ids, 789L)
  parsed <- parseAtlasIds("12, abc, 0")
  expect_equal(parsed$ids, 12L)
  expect_equal(parsed$invalid, c("abc", "0"))
  expect_length(parseAtlasIds("  ")$ids, 0)
})

test_that("parseAtlasIds finds the id in the different shapes of Atlas and WebAPI links", {
  links <- c(
    "https://atlas.example/#/cohortdefinition/98149",
    "https://atlas.example/atlas3/#/cohorts/98149",
    "https://atlas.example/atlas3/#/cohorts/98149/definition",
    "https://atlas.example:8443/atlas/#/cohortdefinition/98149/generation?x=1",
    "https://atlas.example/WebAPI/cohortdefinition/98149",
    "https://atlas.example/atlas/#/cohort-definitions/98149",
    "https://atlas.example/atlas/%23/cohortdefinition/98149",
    "<https://atlas.example/atlas/#/cohortdefinition/98149>.",
    "https://atlas.example/atlas/#/cohortdefinition/98149\u200b",
    "https://atlas.example/atlas/?cohortId=98149"
  )
  for (link in links) {
    parsed <- parseAtlasIds(link)
    expect_equal(parsed$ids, 98149L, info = link)
    expect_length(parsed$invalid, 0)
  }
  expect_equal(parseAtlasIds(links[grepl(":8443", links)])$hosts, "https://atlas.example:8443")
  expect_equal(parseAtlasIds("https://atlas.example/atlas/#/home")$invalid, "https://atlas.example/atlas/#/home")
  mixed <- parseAtlasIds("12, https://atlas.example/#/cohortdefinition/34 abc")
  expect_equal(mixed$ids, c(12L, 34L))
  expect_equal(mixed$invalid, "abc")
})

test_that("parseAtlasCohortResponse takes the expression as a string or an object", {
  asString <- parseAtlasCohortResponse(list(id = 5, name = "Asthma", description = NULL, expression = atlasCohortJson()))
  expect_equal(asString$atlasId, 5L)
  expect_equal(asString$name, "Asthma")
  expect_equal(asString$description, "")
  expect_true(validateCirceJson(asString$json)$ok)

  asObject <- parseAtlasCohortResponse(
    list(name = "Asthma", expression = jsonlite::fromJSON(atlasCohortJson(), simplifyVector = FALSE)), id = 7
  )
  expect_equal(asObject$atlasId, 7L)
  expect_true(validateCirceJson(asObject$json)$ok)
  expect_error(parseAtlasCohortResponse(list(name = "x")), "no cohort expression")
})

test_that("circeOverview lists concept sets and inclusion rules", {
  overview <- circeOverview(atlasCohortJson())
  expect_equal(overview$conceptSets, "Asthma")
  expect_equal(overview$inclusionRules, "Age 18+")
  expect_equal(overview$primaryCriteria, 1L)
  expect_length(circeOverview("not json")$conceptSets, 0)
})

test_that("addUserCohortDefinition adds several definitions, skips duplicates and rejects invalid JSON", {
  definitions <- addUserCohortDefinition(emptyUserCohortDefinitions(), "First", atlasCohortJson(), "Pasted")
  expect_equal(nrow(definitions), 1)
  definitions <- addUserCohortDefinition(definitions, "", '{"PrimaryCriteria":{}}', "Atlas", atlasId = 42L)
  expect_equal(nrow(definitions), 2)
  expect_equal(definitions$name[2], "Atlas cohort 42")
  expect_false(any(duplicated(definitions$key)))

  again <- addUserCohortDefinition(definitions, "Same", paste0(" ", atlasCohortJson()), "Pasted")
  expect_true(attr(again, "duplicate"))
  expect_equal(nrow(again), 2)

  expect_error(addUserCohortDefinition(definitions, "Bad", '{"a": 1}', "Pasted"), "PrimaryCriteria")
})
