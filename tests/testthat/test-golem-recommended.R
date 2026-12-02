test_that("app ui", {
  ui <- app_ui()
  golem::expect_shinytaglist(ui)
  # Check that formals have not been removed
  fmls <- formals(app_ui)
  for (i in c("request")) {
    expect_true(i %in% names(fmls))
  }
})

test_that("app server", {
  server <- app_server
  expect_type(server, "closure")
  # Check that formals have not been removed
  fmls <- formals(app_server)
  for (i in c("input", "output", "session")) {
    expect_true(i %in% names(fmls))
  }
})

test_that(
  "app_sys works",
  {
    expect_true(
      app_sys("golem-config.yml") != ""
    )
  }
)

test_that(
  "golem-config works",
  {
    config_file <- app_sys("golem-config.yml")
    skip_if(config_file == "")

    expect_true(
      get_golem_config(
        "app_prod",
        config = "shinymanager",
        file = config_file
      )
    )
    expect_false(
      get_golem_config(
        "app_prod",
        config = "dev",
        file = config_file
      )
    )
  }
)

# Configure this test to fit your need.
# testServer() function makes it possible to test code in server functions and modules, without needing to run the full Shiny application
# testServer(app_server, {
# 
#   # Set and test an input
#   session$setInputs(x = 2)
#   expect_equal(input$x, 2)
# 
#   # Example of tests you can do on the server:
#   # - Checking reactiveValues
#   # expect_equal(r$lg, 'EN')
#   # - Checking output
#   # expect_equal(output$txt, "Text")
# })

# Configure this test to fit your need
describe(
  "app launches",
  {
    it("Errors if required data is not available", {
      temp_folder <- tempfile(tmpdir = tempdir())
      dir.create(temp_folder)
      
      withr::with_envvar(
        list("GOLEM_CONFIG_ACTIVE" = "test"), 
        expect_error(
        run_app(
          data_folder = temp_folder, 
          onStart = \(){onStop(\(){unlink(temp_folder, recursive = TRUE)})}
          ), 
        "Cannot find"
        )
      )
    })
  }
)

describe("get_timeline_default() works", {
  write_config <- function(lines) {
    config_file <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
    writeLines(c("default:", lines), config_file)
    config_file
  }
  it("uses the defaults in the package config", {
    expect_true(get_timeline_default("common_forms"))
    expect_false(get_timeline_default("study_forms"))
  })
  it("falls back to TRUE for common forms and FALSE for study forms if not set", {
    config_file <- write_config("  app_prod: no")
    expect_true(get_timeline_default("common_forms", file = config_file))
    expect_false(get_timeline_default("study_forms", file = config_file))
  })
  it("uses the values set in the config", {
    config_file <- write_config(c(
      "  show_timeline_common_forms: FALSE",
      "  show_timeline_study_forms: TRUE"
    ))
    expect_false(get_timeline_default("common_forms", file = config_file))
    expect_true(get_timeline_default("study_forms", file = config_file))
  })
  it("warns and uses the fallback if the config value is not a single logical", {
    config_file <- write_config("  show_timeline_study_forms: maybe")
    expect_warning(
      expect_false(get_timeline_default("study_forms", file = config_file)),
      "should be TRUE or FALSE"
    )
  })
})

