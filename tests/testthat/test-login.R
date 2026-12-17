test_that("getLoginUrl is NULL unless set", {
  withr::local_envvar(PEGASUS_LOGIN_URL = "")
  expect_null(getLoginUrl())
  withr::local_envvar(PEGASUS_LOGIN_URL = " https://c.example/login?returnto={returnTo} ")
  expect_equal(getLoginUrl(), "https://c.example/login?returnto={returnTo}")
})

test_that("isValidDraft needs a definition with text", {
  expect_true(isValidDraft(list(name = "A", definition = "Has x")))
  expect_false(isValidDraft(list(name = "A", definition = "  ")))
  expect_false(isValidDraft(list(name = "A")))
  expect_false(isValidDraft(NULL))
  expect_false(isValidDraft("text"))
})

test_that("draftName tolerates a missing name", {
  expect_equal(draftName(list(name = "  Asthma ", definition = "x")), cleanPhenotypeName("  Asthma "))
  expect_equal(draftName(list(definition = "x")), "")
})

test_that("loginButton is hidden without a login URL and carries the ids otherwise", {
  expect_null(loginButton(NULL))
  html <- as.character(loginButton("https://c.example/login?returnto={returnTo}", nameId = "create-saveName",
                                   definitionId = "create-definition"))
  expect_match(html, 'data-name-id="create-saveName"', fixed = TRUE)
  expect_match(html, 'data-definition-id="create-definition"', fixed = TRUE)
  expect_match(html, "pegasusLogin(this)", fixed = TRUE)
})

test_that("custom message handlers take one argument, as Shiny requires", {
  expect_match(loginScript, "addCustomMessageHandler\\('pegasusClearDraft', function\\(message\\)")
})
