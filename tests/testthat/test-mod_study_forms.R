describe(
  "mod_study_forms. Feature 1 | Load application module in isolation.",
  {
    it("Can load the module UI, with functioning internal parameters.", {
      ui <- mod_study_forms_ui(
        id = "test",
        form = "Vital signs",
        form_items = ""
      )
      golem::expect_shinytag(ui)
      # Check that formals have not been removed
      fmls <- formals(mod_study_forms_ui)
      for (i in c("id")){
        expect_true(i %in% names(fmls))
      }
    })
    
    it("Can load the module server, with functioning internal parameters.", {
      testargs <- list(
        form = "Vital signs",
        form_data = reactiveVal(),
        form_review_data = reactiveVal(),
        form_items = "",
        active_subject = reactiveVal("DEU_02_482"),
        id_item = c("subject_id", "event_name", "item_group", 
                    "form_repeat", "item_name"),
        table_names = NULL,
        item_info = data.frame()
      )
      testServer(mod_study_forms_server, args = testargs , {
        ns <- session$ns
        expect_true(inherits(ns, "function"))
        expect_true(grepl(id, ns("")))
        expect_true(grepl("test", ns("test")))
      })
    })
  }
)
describe(
  "mod_study_forms. Feature 2 | View forms with study-specific data. 
      As a user, I want to be able to view a form with
      study-specific data. The forms will be specified with a study-specific
      metadata file. ",
  {
    # If all data are specified as continuous data points, the module has two viewing modes:
    #   one showing interactive figures, with the data shown in continuous figures,
    # and one with the data in table form, with the data shown with their
    # original units (if applicable).
    set.seed(2023)
    appdata <- get_appdata(clinsightful_data)
    rev_data <- get_review_data(appdata[["Vital signs"]]) |>
      dplyr::mutate(
        id = dplyr::row_number(),
        reviewed = sample(c("Yes", "No"), dplyr::n(), replace = TRUE),
        status = sample(c("new", "old", "updated"), dplyr::n(), replace = TRUE)
      )
    form_items <- with(metadata$study_forms, item_name[item_group == "Vital signs"])
    form_items <- setNames(simplify_string(form_items), form_items)
    testargs <- list(
      form = "Vital signs",
      form_data = reactiveVal(appdata[["Vital signs"]]),
      form_review_data = reactiveVal(rev_data),
      active_subject = reactiveVal("NLD_05_561"),
      id_item = c("subject_id", "event_name", "item_group",
                  "form_repeat", "item_name"),
      form_items = form_items,
      table_names = NULL,
      item_info = metadata$form_level_data[metadata$form_level_data$item_group == "Vital signs", ]
    )
    it("Scenario 1 - Figure data. Given subject id is set to NLD_05_561, and form filter set to 'pulse' and
       'bmi', I expect that [fig_data] contains a data frame with only items 'BMI' and 'Pulse',
        and that a plotly [dynamic_figure] contains a plotly htmlwidget figure,
        and that the figure outputcontains a valid JSON object", {
          testServer(mod_study_forms_server, args = testargs, {
            ns <- session$ns
            session$userData$review_type <- reactiveVal("subject")
            session$setInputs(filter = c("pulse", "bmi"))
            expect_true(is.data.frame(fig_data()))
            expect_equal(as.character(unique(fig_data()$item_name)), c("BMI", "Pulse"))
            expect_equal(class(dynamic_figure()), c("plotly", "htmlwidget"))
            expect_true(inherits(output[["figure"]], "json"))
          })
        })
    it(
      "Scenario 2 - Figure height. Given subject id NLD_05_561, 
          I expect that the figure is 425 pixels high if one item is selected, 
          and that, with more items selected, the height is 200 pixels plus 
          150 pixels for each row of two figures", 
      {
        testServer(mod_study_forms_server, args = testargs, {
          session$userData$review_type <- reactiveVal("subject")
          get_fig_height <- function(filter){
            session$setInputs(filter = filter)
            # figure data is debounced:
            session$elapse(1000)
            jsonlite::fromJSON(output[["figure"]])$x$layout$height
          }
          expect_equal(get_fig_height("pulse"), 425)
          expect_equal(get_fig_height(c("pulse", "bmi")), 350)
          # three figures are shown in two rows:
          expect_equal(get_fig_height(c("pulse", "bmi", "temperature")), 500)
        })
      }
    )

    it(
      "Scenario 3 - Table data without 'show_all'. Given subject id NLD_05_561,
          and input value 'show_all' is set to 'FALSE',
          I expect that a valid JSON output table will be created",
      {
        testServer(mod_study_forms_server, args = testargs, {
          ns <- session$ns
          session$userData$review_type <- reactiveVal("subject")
          session$setInputs(
            filter = c("pulse", "BMI"),
            show_all = FALSE
          )
          expect_true(inherits(output[["review_form_tbl-table"]], "json"))
        })
      })
    it(
      "Scenario 4 - Given subject id NLD_05_561,
          and the input value [show_all] is set to 'TRUE',
          I expect that a valid JSON output table will be created", {
            testServer(mod_study_forms_server, args = testargs, {
              ns <- session$ns
              session$userData$review_type <- reactiveVal("subject")
              session$setInputs(
                filter = c("pulse", "BMI"),
                show_all = TRUE
              )
              expect_true(inherits(output[["review_form_tbl-table"]], "json"))
            })
          })
  }
)

describe(
  "Feature 4 | Highlight data that is not yet reviewed. 
    As a user, I want to be able to see data that has not yet been 
    reviewed highlighted", 
  {
    set.seed(2023)
    appdata <- get_appdata(clinsightful_data)
    rev_data <- get_review_data(appdata[["Vital signs"]]) |> 
      dplyr::mutate(
        id = dplyr::row_number(),
        reviewed = sample(c("Yes", "No"), dplyr::n(), replace = TRUE),
        status = sample(c("new", "old", "updated"), dplyr::n(), replace = TRUE)
      )
    
    testargs <- list(
      form = "Vital signs",
      form_data = reactiveVal(appdata[["Vital signs"]]),
      form_review_data = reactiveVal(rev_data),
      active_subject = reactiveVal("NLD_05_561"),
      id_item = c("subject_id", "event_name", "item_group", 
                  "form_repeat", "item_name"),
      form_items = with(metadata$study_forms, item_name[item_group == "Vital signs"]),
      item_info = metadata$form_level_data[metadata$form_level_data$item_group == "Vital signs", ]
    )
    it(
      "Scenario 1 - Review status information. Given subject id is set to '885',
        and the form set to 'Vital signs',
        and the filter set to 'pulse' and 'bmi',
        I expect that [fig_data] contains a column named 'reviewed',
        and that the 'reviewed' column contains the values 'Yes' or 'No'.", 
      {
        testServer(mod_study_forms_server, args = testargs, {
          ns <- session$ns
          session$userData$review_type <- reactiveVal("subject")
          session$setInputs(filter = c("pulse", "BMI"))
          expect_true(is.data.frame(fig_data()))
          expect_true("reviewed" %in% names(fig_data()))
          rev_col <- fig_data()$reviewed 
          expect_equal(sort(unique(rev_col)), c("No", "Yes"))
        })
      }
    )
    
    it(
      "Scenario 2 - Showing review status. 
        Given a test data set with random test data, 
        and [subject_id] is set to  'NLD_06_755',
        and form is set to 'Vital signs',
        and the filter is set to 'temperature',
        I expect that in the [fig_data] only temperature data is shown,
        with the first two measurements being old and the last being new,
        and that in the figure the data of subject 'NLD_06_755' is highlighted,
        with the last data point being shown as a bigger dot indicating it 
        needs to be reviewed,
        and that, after switching to table view,
        it shows the table with not yet reviewed data highlighted.",
      {
        form_items <- with(metadata$study_forms, item_name[item_group == "Vital signs"])
        form_items <- setNames(simplify_string(form_items), form_items)
        test_ui <- function(request){
          tagList(
            golem_add_external_resources(),
            shinyjs::useShinyjs(),
            bslib::page_navbar(
              mod_study_forms_ui(
                "test", 
                form = "Vital signs", 
                form_items = form_items
              )
            ),
          )
        }
        
        test_server <- function(input, output, session){
          session$userData$review_type <- reactiveVal()
          mod_study_forms_server(
            id = "test",
            form = "Vital signs",
            form_data = reactiveVal(appdata[["Vital signs"]]),
            form_review_data = reactiveVal(rev_data),
            active_subject = reactiveVal("NLD_06_755"),
            id_item = c("subject_id", "event_name", "item_group", 
                        "form_repeat", "item_name"),
            form_items = form_items,
            item_info = metadata$form_level_data[metadata$form_level_data$item_group == "Vital signs", ]
          )
        }
        test_app <- shinyApp(test_ui, test_server)
        app <- shinytest2::AppDriver$new(
          app_dir = test_app, 
          name = "study_forms",
          width = 1619, 
          height = 955
        )
        withr::defer(app$stop())
        app$set_inputs("test-filter" = "temperature")
        app$wait_for_idle(1100)
        export_names <- c(
          "test-fig_data", 
          "test-review_form_tbl-table_data"
        )
        app$expect_values(
          output = TRUE, 
          export = export_names, 
          transform = snapshot_drop_keys()
        )
        df <- app$get_value(export = "test-fig_data")
        expect_equal(as.character(unique(df$item_name)), "Temperature")
        expect_equal(with(df, reviewed[subject_id == "NLD_06_755"]), c("Yes", "Yes", "No"))
        # A single figure has a fixed height:
        fig_json <- jsonlite::fromJSON(app$get_value(output = "test-figure"))
        expect_equal(fig_json$x$layout$height, 425)
        app$set_inputs("test-switch_view" = "table")
        app$wait_for_idle()
        app$expect_values(
          output = TRUE, 
          export = export_names,
          transform = snapshot_drop_keys()
        )
      }
    )
    
  }
)

describe(
  "Feature 5 | Toggle background patterns. As a user, I want be able to turn 
  on the patterns of all participants in the background of the time series figures.", 
  {
    it(
      "Scenario 1 - Toggle background patterns. Given subject id is set to 'BEL_04_133',
        and the form set to 'Vital signs',
        and the filter set to 'temperature',
        and I switch [show_all_participants]' to TRUE,
        I expect that I see a time series figure of Temperature of all subjects,
        with the pattern of subject BEL_04_133 highlighted, 
        and that, after switching [show_all_hover_labels] to TRUE,
        I can see the hover labels of all subjects' data points, including the 
        ones that are not highlighted.
        ",
      {
        set.seed(2025)
        vs_data <- get_appdata(clinsightful_data)[["Vital signs"]] |> 
          # for smalled snapshot later:
          subset(subject_id %in% c("BEL_04_133", "NLD_06_893", "DEU_02_866"))
        rev_data <- get_review_data(vs_data) |> 
          dplyr::mutate(
            id = dplyr::row_number(),
            reviewed = sample(c("Yes", "No"), dplyr::n(), replace = TRUE),
            status = sample(c("new", "old", "updated"), dplyr::n(), replace = TRUE)
          )
        form_items <- with(metadata$study_forms, item_name[item_group == "Vital signs"])
        form_items <- setNames(simplify_string(form_items), form_items)
        test_ui <- function(request){
          tagList(
            golem_add_external_resources(),
            shinyjs::useShinyjs(),
            bslib::page_navbar(
              mod_study_forms_ui(
                "test", 
                form = "Vital signs", 
                form_items = form_items
              )
            ),
          )
        }
        
        test_server <- function(input, output, session){
          session$userData$review_type <- reactiveVal()
          mod_study_forms_server(
            id = "test",
            form = "Vital signs",
            form_data = reactiveVal(vs_data),
            form_review_data = reactiveVal(rev_data),
            active_subject = reactiveVal("BEL_04_133"),
            id_item = c("subject_id", "event_name", "item_group", 
                        "form_repeat", "item_name"),
            form_items = form_items,
            item_info = data.frame(
              item_group = "Vital signs",
              item_scale = TRUE,
              use_unscaled_limits = TRUE,
              review_required = TRUE
            )
          )
        }
        test_app <- shinyApp(test_ui, test_server)
        app <- shinytest2::AppDriver$new(
          app_dir = test_app, 
          name = "study_forms_figs",
          width = 1619, 
          height = 955
        )
        withr::defer(app$stop())
        app$set_inputs(
          "test-transformation_graph" = "none",
          "test-filter" = "temperature",
          "test-show_all_participants" = TRUE
          )
        app$wait_for_idle(1100)
        
        ## Snap 001
        app$expect_values(
          input = c("test-show_all_participants", "test-show_all_hover_labels"), 
          output = TRUE,
          transform = snapshot_drop_keys()
        )
        
        app$set_inputs("test-show_all_hover_labels" = TRUE)
        app$wait_for_idle()
        
        ## Snap 002
        
        hover_labels <- unlist(jsonlite::fromJSON(app$get_value(output = "test-figure"))$x$data$text)
        hover_labels <- hover_labels[!is.na(hover_labels) & hover_labels != ""]
        expect_false(all(grepl("BEL_04_133", hover_labels)))
        expect_true(all(grepl("DEU_02_866|NLD_06_893|BEL_04_133", hover_labels)))
        
        app$expect_values(
          input = c("test-show_all_participants", "test-show_all_hover_labels"),
          transform = snapshot_drop_keys()
        )
        #############
        ####### Verify transformation button:
        ###############
        app$set_inputs(
          "test-show_all_hover_labels" = FALSE,
          "test-show_all_participants" = FALSE,
          "test-transformation_graph" = "scaled"
        )
        ## Snap 003
        app$expect_values(
          input = c("test-show_all_participants", "test-show_all_hover_labels", "test-transformation_graph"), 
          output = "test-figure",
          transform = snapshot_drop_keys()
        )
      }
    )
  }
)

describe(
  "Feature 6 | Toggle transformation. As a user, I want be able to change 
    transformation type to show in tables and figures if transformed data is available.", 
  {
    it(
      "Scenario 1 - Toggle Transformation. Given subject id is set to 'BEL_04_133',
        and the form set to 'CBC regular',
        and the filter set to 'Haemoglobin',
        and scaled, non-transformed, and standardized data is available,
        I expect that I can toggle between transformations.",
      {
        set.seed(2025)
        app_data <- clinsightful_data[clinsightful_data$item_group == "CBC regular", ] |> 
          subset(subject_id %in% c("BEL_04_133", "NLD_06_893", "DEU_02_866")) |> 
          dplyr::mutate(
            value_standardized = suppressWarnings(100*as.numeric(item_value)),
            lower_lim_standardized = 100*lower_lim,
            upper_lim_standardized = 100*upper_lim,
            unit_standardized = "ClinSight Units"
          ) |> 
          get_appdata()
          
        cbc_data <- app_data[["CBC regular"]]
        
        rev_data <- get_review_data(cbc_data) |> 
          dplyr::mutate(
            id = dplyr::row_number(),
            reviewed = sample(c("Yes", "No"), dplyr::n(), replace = TRUE),
            status = sample(c("new", "old", "updated"), dplyr::n(), replace = TRUE)
          )
        form_items <- with(metadata$study_forms, item_name[item_group == "CBC regular"])
        form_items <- setNames(simplify_string(form_items), form_items)
        test_ui <- function(request){
          tagList(
            golem_add_external_resources(),
            shinyjs::useShinyjs(),
            bslib::page_navbar(
              mod_study_forms_ui(
                "test", 
                form = "CBC regular", 
                form_items = form_items
              )
            ),
          )
        }
        
        test_server <- function(input, output, session){
          session$userData$review_type <- reactiveVal()
          mod_study_forms_server(
            id = "test",
            form = "CBC regular",
            form_data = reactiveVal(cbc_data),
            form_review_data = reactiveVal(rev_data),
            active_subject = reactiveVal("BEL_04_133"),
            id_item = c("subject_id", "event_name", "item_group", 
                        "form_repeat", "item_name"),
            form_items = form_items,
            item_info = data.frame(
              item_group = "CBC regular",
              item_scale = TRUE,
              use_unscaled_limits = TRUE,
              review_required = TRUE
            )
          )
        }
        test_app <- shinyApp(test_ui, test_server)
        
        app <- shinytest2::AppDriver$new(
          app_dir = test_app, 
          name = "transformations",
          width = 1619, 
          height = 955
        )
        withr::defer(app$stop())
        
        app$set_inputs(
          "test-transformation_graph" = "none",
          "test-filter" = "haemoglobin"
          )
        app$wait_for_idle(800)
        y_values <- jsonlite::fromJSON(app$get_value(output = "test-figure"))
        y_values <- unlist(y_values$x$data$y)
        
        selected_data <- cbc_data |> 
          dplyr::filter(subject_id == "BEL_04_133", item_name == "Haemoglobin")
        expect_true(all(unique(selected_data$item_value) %in% y_values))
        
        app$set_inputs("test-transformation_graph" = "standardized")
        app$wait_for_idle(800)
        y_standardized <- jsonlite::fromJSON(app$get_value(output = "test-figure"))
        y_standardized <- unlist(y_standardized$x$data$y)
        
        expect_equal(y_standardized, y_values*100)
        
        app$set_inputs("test-transformation_graph" = "scaled")
        app$wait_for_idle(800)
        y_scaled <- jsonlite::fromJSON(app$get_value(output = "test-figure"))
        y_scaled <- unlist(y_scaled$x$data$y)
        
        selected_data <- cbc_data |> 
          dplyr::filter(subject_id == "BEL_04_133", item_name == "Haemoglobin")
        expect_true(all(c(unique(selected_data$value_scaled), 0, 1) %in% y_scaled))
      }
    )
  }
)

