test_that("vectorized condiction are correctly managed", {

  withr::local_envvar(c(`_R_CHECK_LENGTH_1_LOGIC2_` = "true"))
  withr::local_options(
    list(googleAuthR.scopes.selected = c("foo", "bar"))
  )

  # The original error to avoid was 
  # "'length(x) = 2 > 1' in coercion to 'logical(1)'"
  expect_error(
    googleAuthR::gar_auth(),
    "Non-interactive session and no authentication email selected"
  )
})

test_that("gar_set_client works with only web_json or only json", {
  withr::local_envvar(c(
    GAR_CLIENT_JSON = "",
    GAR_CLIENT_WEB_JSON = "",
    GAR_WEB_CLIENTID = "",
    GAR_WEB_CLIENT_SECRET = "",
    GAR_SCOPES = ""
  ))
  withr::local_options(list(
    googleAuthR.client_id = NULL,
    googleAuthR.client_secret = NULL,
    googleAuthR.webapp.client_id = NULL,
    googleAuthR.webapp.client_secret = NULL,
    googleAuthR.scopes.selected = NULL
  ))
  original_app <- gar_oauth_app()
  withr::defer(
    suppressWarnings(
      gar_auth_configure(app = original_app),
      classes = "lifecycle_warning_deprecated"
    )
  )

  web_file <- withr::local_tempfile(fileext = ".json")
  writeLines(
    jsonlite::toJSON(
      list(web = list(
        client_id = "web-cid",
        project_id = "web-proj",
        client_secret = "web-csec"
      )),
      auto_unbox = TRUE
    ),
    web_file
  )

  # Default activate = "offline" with only web_json should not error (#234)
  pid <- gar_set_client(web_json = web_file)
  expect_equal(pid, "web-proj")
  expect_equal(getOption("googleAuthR.webapp.client_id"), "web-cid")
  expect_equal(getOption("googleAuthR.webapp.client_secret"), "web-csec")

  # Explicit activate = "web" with only web_json
  pid_web <- suppressWarnings(
    gar_set_client(json = "", web_json = web_file, activate = "web"),
    classes = "lifecycle_warning_deprecated"
  )
  expect_equal(pid_web, "web-proj")
  expect_equal(gar_oauth_app()$key, "web-cid")

  # Explicit activate = "web" with only installed json should also return project_id
  installed_file <- withr::local_tempfile(fileext = ".json")
  writeLines(
    jsonlite::toJSON(
      list(installed = list(
        client_id = "inst-cid",
        project_id = "inst-proj",
        client_secret = "inst-csec"
      )),
      auto_unbox = TRUE
    ),
    installed_file
  )
  pid_inst <- gar_set_client(json = installed_file, web_json = "", activate = "web")
  expect_equal(pid_inst, "inst-proj")
})
