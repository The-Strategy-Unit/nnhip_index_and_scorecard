# server ----------------------------------------------------------------------
server <- function(input, output, session) {
  # decide whether to use local test data or not
  use_test_data <- getOption(x = "use_test_data", default = FALSE)

  # conditionally load the pin or from `validation$data` if testing locally
  if (use_test_data) {
    df_raw <- get0("validation", envir = .GlobalEnv, ifnotfound = NULL)$data |>
      shiny::reactive()
    pin_version <- 0 |> shiny::reactive()
    pin_time <- Sys.time() |> shiny::reactive()
  } else {
    # read pin reactively every hour --------------------------------------------
    df_raw <- pins::pin_reactive_read(
      board = board,
      name = pin_name,
      interval = 1e3 * 60 * 60 # check hourly
    )

    # read the pin version for use as a cache key
    pin_version <- shiny::reactive({
      # check for updates to the version each hour
      shiny::invalidateLater(
        millis = 1e3 * 60 * 60 + 1,
        session = shiny::getDefaultReactiveDomain()
      )
      pins::pin_meta(board = board, name = pin_name)$version
    })

    # make the pin version reactable ... again - not sure why required, but works
    pin_version_r <- shiny::reactive({
      shiny::req(pin_version)
      pin_version
    })

    # read the pin created date for data age
    pin_time <- shiny::reactive({
      # check for updates to the time each hour
      shiny::invalidateLater(
        millis = 1e3 * 60 * 60 + 1,
        session = shiny::getDefaultReactiveDomain()
      )
      pins::pin_meta(board = board, name = pin_name)$created
    })
  }

  # read the pin for issues / changelog
  df_issues <- pins::pin_reactive_read(
    board = board,
    name = pin_name_issues,
    interval = 60 * 60 * 1000 # check hourly
  )

  # read the pin for comparator data
  df_comparators <- pins::pin_reactive_read(
    board = board,
    name = pin_name_comparators,
    interval = 60 * 60 * 1000 # check hourly
  )

  # pre-process the data ------------------------------------------------------
  df <- shiny::reactive({
    req(df_raw())

    # process the data to make it ready for use in the app
    df_return <-
      df_raw() |>
      # ensure there is a consistent 'metric' for each block of values
      add_metric_column_to_df() |>
      # ensure counts below threshold are suppressed
      suppress_counts() |>
      # prepare columns for use in select inputs
      factorise_columns() |>
      # indicate whether place-month has record of engagement with target cohort
      add_active_engagement_columns() |>
      # add data quality flags to places
      add_data_quality_flag()

    return(df_return)
  })

  # prepare the national data, depending on whether HQ places are required
  df_national <- shiny::reactive({
    req(df())

    df_return <-
      if (input_selected_quality_national()) {
        df() |> dplyr::filter(flag_high_dq == TRUE)
      } else {
        df()
      }

    return(df_return)
  })

  # derived lists for UI inputs -----------------------------------------------
  df_places <- shiny::reactive({
    df()$place |> unique() |> sort() |> factor()
  })

  metrics <- shiny::reactive({
    req(df())
    df() |>
      dplyr::filter_out(metric_block == 15) |>
      dplyr::distinct(metric) |>
      dplyr::pull(metric)
  })

  df_months <- shiny::reactive({
    df()$month_zoo |> unique() |> sort(decreasing = TRUE) |> zoo::yearmon()
  })

  # filtering reactives -------------------------------------------------------
  # update the df for the selected place
  df_selected_place <- shiny::reactive({
    req(df(), input$selected_place)

    out <- df() |> dplyr::filter(place == input$selected_place)
    req(nrow(out) > 0)

    return(out)
  })

  # update the df for the selected month (useful for funnel plots)
  df_selected_month <- shiny::reactive({
    req(df(), input$selected_month)

    sel_month <- input$selected_month |> zoo::as.yearmon()

    out <- df() |> dplyr::filter(month_zoo == sel_month)
    req(nrow(out) > 0)

    return(out)
  })

  # list of months for the selected place
  filtered_months <- shiny::reactive({
    req(df_selected_place())

    df_selected_place() |>
      dplyr::pull(month_zoo) |>
      unique() |>
      sort() |>
      zoo::yearmon()
  })

  # list of months for the national views
  national_months <- shiny::reactive({
    req(df_national())

    df_national() |>
      dplyr::pull(month_zoo) |>
      unique() |>
      sort() |>
      zoo::yearmon()
  })

  # get the latest / current month
  filtered_month_current <- shiny::reactive({
    req(filtered_months())

    filtered_months() |> tail(n = 1L)
  })

  national_month_current <- shiny::reactive({
    req(national_months())

    national_months() |> tail(n = 1L)
  })

  # get the month before the current one
  filtered_month_previous <- shiny::reactive({
    req(filtered_months())

    filtered_months() |> tail(n = 2L) |> min()
  })

  national_month_previous <- shiny::reactive({
    req(national_months())

    national_months() |> tail(n = 2L) |> min()
  })

  # get a list of metrics
  filtered_metrics <- shiny::reactive({
    req(df_selected_place())

    df_selected_place() |>
      dplyr::filter_out(metric_block == 15) |>
      dplyr::distinct(metric) |>
      dplyr::pull(metric)
  })

  # ui reactives --------------------------------------------------------------
  input_selected_place <- shiny::reactive({
    shiny::req(input$selected_place)
    input$selected_place
  })

  input_selected_metric_national <- shiny::reactive({
    req(input$selected_metric_national)
    input$selected_metric_national
  })

  input_selected_metric <- shiny::reactive({
    req(input$selected_metric)
    input$selected_metric
  })

  input_selected_month <- shiny::reactive({
    req(input$selected_month)
    input$selected_month |> zoo::as.yearmon()
  })

  input_selected_month_national <- shiny::reactive({
    req(input$selected_month_national)
    input$selected_month_national |> zoo::as.yearmon()
  })

  input_selected_demographic <- shiny::reactive({
    shiny::req(input$selected_demographic)
    input$selected_demographic
  })

  input_selected_quality_national <- shiny::reactive({
    isTRUE(input$national_high_quality_data_places)
  })

  input_selected_show_mean <- shiny::reactive({
    isTRUE(input$national_spaghetti_mean)
  })

  input_selected_show_mean_place <- shiny::reactive({
    isTRUE(input$place_spaghetti_mean)
  })

  input_selected_show_median <- shiny::reactive({
    isTRUE(input$national_spaghetti_median)
  })

  input_selected_show_median_place <- shiny::reactive({
    isTRUE(input$place_spaghetti_median)
  })

  input_selected_show_places <- shiny::reactive({
    isTRUE(input$show_places)
  })

  input_selected_show_similar_trajectories <- shiny::reactive({
    isTRUE(input$show_similar_trajectories)
  })

  input_selected_show_engagement_period <- shiny::reactive({
    isTRUE(input$show_engagement_month)
  })

  input_selected_show_comparator <- shiny::reactive({
    isTRUE(input$show_matched_comparison)
  })

  # ui observers --------------------------------------------------------------
  shiny::observeEvent(input$start_tour, {
    # test - conductor
    conductor$init()$start()
  })

  # update ui inputs ----------------------------------------------------------
  # update the data refresh time
  mod_utils_last_updated_server(
    id = "national",
    time = pin_time
  )
  mod_utils_last_updated_server(
    id = "place",
    time = pin_time
  )

  # update the available places
  shiny::observe({
    shiny::updateSelectizeInput(
      session = session,
      inputId = "selected_place",
      choices = df_places(),
      server = TRUE
    )
  })

  # update the available metrics (national-level)
  shiny::observe({
    shiny::updateSelectizeInput(
      session = session,
      inputId = "selected_metric_national",
      choices = metrics()
    )
  })

  # update the available metrics (place-level)
  shiny::observe({
    shiny::updateSelectizeInput(
      session = session,
      inputId = "selected_metric",
      # choices = filtered_metrics()
      choices = metrics()
    )
  })

  # update the available months
  shiny::observe({
    shiny::updateSelectizeInput(
      session = session,
      inputId = "selected_month",
      choices = df_months() |> as.character(), # need to send the labels
      server = FALSE # important!
    )
  })

  # update the available months in the national overview tab
  shiny::observe({
    req(df_months(), national_month_current())

    # exclude the national current month from the options
    months <- df_months()[!df_months() %in% national_month_current()]

    # update the ui input
    shiny::updateSelectizeInput(
      session = session,
      inputId = "selected_month_national",
      choices = months |> as.character(), # need to send the labels
      selected = months |> min() |> as.character(),
      server = FALSE # important!
    )
  })

  # update the available demographic splits
  shiny::observe({
    shiny::updateSelectInput(
      session = session,
      inputId = "selected_demographic",
      choices = df() |>
        dplyr::distinct(demographic_type) |>
        dplyr::filter_out(demographic_type == "Total") |>
        dplyr::pull(demographic_type) |>
        unique() |>
        as.character()
    )
  })

  # outputs -------------------------------------------------------------------

  ## national dashboard -------------------------------------------------------
  mod_national_overview_server(
    id = "national_overview",
    df = df_national,
    month_current = national_month_current,
    month_comparison = input_selected_month_national
  )

  ## national demographic splits ----------------------------------------------
  mod_national_demographics_server(
    id = "national_demographics",
    df = df_national,
    selected_demographic = input_selected_demographic,
    hq_flag = input_selected_quality_national,
    df_version = pin_version_r
  )

  ## national engagement plot -------------------------------------------------
  mod_national_engagement_server(
    id = "national_engagement",
    df = df
  )

  ## national spaghetti plot --------------------------------------------------
  mod_national_spaghetti_server(
    id = "national_spaghetti",
    df = df_national,
    flag_hq = input_selected_quality_national,
    metric = input_selected_metric_national,
    show_mean = input_selected_show_mean,
    show_median = input_selected_show_median,
    df_version = pin_version_r
  )

  ## national data coverage ---------------------------------------------------
  mod_national_coverage_server(
    id = "national_coverage",
    df = df
  )

  ## national issues log ------------------------------------------------------
  mod_national_changelog_server(
    id = "national_changelog",
    df_issues = df_issues
  )

  ## place dashboard ----------------------------------------------------------
  # card header text
  output$place_header <- input_selected_place

  # module server call
  mod_place_overview_server(
    id = "place_overview",
    df = df,
    place = input_selected_place,
    month_current = filtered_month_current,
    month_previous = filtered_month_previous
  )

  ## place funnel -------------------------------------------------------------
  # module server call
  mod_place_funnel_server(
    id = "place_funnel",
    df = df_selected_month,
    place = input_selected_place,
    metric = input_selected_metric,
    month = input_selected_month,
    df_version = pin_version_r
  )

  ## place spaghetti plot -----------------------------------------------------
  # module server call
  mod_place_spaghetti_server(
    id = "place_spaghetti",
    df = df,
    df_comparators = df_comparators,
    metric = input_selected_metric,
    place = input_selected_place,
    show_comparator = input_selected_show_comparator,
    show_places = input_selected_show_places,
    show_neighbours = input_selected_show_similar_trajectories,
    show_engagement_month = input_selected_show_engagement_period,
    show_mean = input_selected_show_mean_place,
    show_median = input_selected_show_median_place,
    df_version = pin_version_r
  )

  ## place engagement table ---------------------------------------------------
  # module server call
  mod_place_engagement_server(
    id = "place_engagement",
    df = df,
    place = input_selected_place
  )

  ## place submission table ---------------------------------------------------
  # module server call
  mod_place_submission_server(
    id = "place_submission",
    df = df,
    place = input_selected_place,
    month = input_selected_month,
    pin_version = pin_version_r
  )

  ## place change log ---------------------------------------------------------
  # module server call
  mod_place_changelog_server(
    id = "place_changelog",
    df_issues = df_issues,
    place = input_selected_place
  )
}
