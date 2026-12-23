# -----------------------------------------------------------------------------
# DASHBOARD HELPER FUNCTIONS
# -----------------------------------------------------------------------------

# Data preparation ------------------------------------------------------------

#' Add a metric column to a dataframe
#'
#' @description
#' This function creates a new `metric` column based on `value_type` and fills
#' the metric description upward within each `metric_block`.
#'
#' @param df_raw A data frame loaded from a Connect Pin, which contains the
#' combined monthly aggregate data submissions for the NNHIP project
#'
#' @returns A data frame with an added and filled `metric` column
add_metric_column_to_df <- function(df_raw) {
  df_raw |>
    dplyr::mutate(
      # create a new column called 'metric' which uses the metric details rate description
      metric = dplyr::case_when(
        (metric_id != "P1" & value_type == "rate_per_1000") ~ metric_details,
        (metric_id == "P1" & value_type == "count") ~ metric_details,
        .default = NA_character_
      )
    ) |>
    # fill in the details for the three parts of the metric (count, patients, rate_per_1000)
    tidyr::fill(
      metric,
      .by = metric_block,
      .direction = "up"
    ) |>
    # convert to a factor to speed up selections
    dplyr::mutate(metric = metric |> factor())
}

#' Suppress small counts and flag affected metric blocks
#'
#' @description
#' Applies disclosure control rules to a long-format dataset by:
#' - Marking any count below a specified threshold as suppressed
#' - Replacing suppressed counts int he `value` column with `NA_integer_`
#' - Propagating suppression flags within each `metric_block`
#'
#' This function is designed for datasets where each metric is represented by
#' multiple rows (e.g., `count`, `patients`, `rate_per_1000`), and where small
#' counts must be suppressed before further processing or reshaping.
#'
#' @details
#' The function performs three key operations:
#'
#' **1. Update the `value_suppressed` flag**
#' - If a row already has `value_suppressed == TRUE`, it remains suppressed
#' - If `value_type == "count"` and the count is below `suppression_threshold`,
#'   the row is marked as suppressed
#'
#' **2. Replace suppressed counts in `value`**
#' - Only rows where `value_type == "count"` and the count is below the
#'   threshold are overwritten with `NA_integer_`
#' - Other value types (e.g., `patients`, `rate_per_1000`) are left unchanged
#'
#' **3. Flag entire metric blocks**
#' - A new logical column `count_suppressed` is added
#' - It is `TRUE` for all rows in a `metric_block` if *any* row in that block
#'   has `value_suppressed == TRUE`
#'
#' This block-level flag is especially useful before pivoting wider, since
#' `value_suppressed` typically needs to be dropped during reshaping.
#'
#' @param df_raw A tibble of metrics
#' @param suppression_threshold Integer threshold below which counts should be
#' suppressed. Defaults to `6L`, consistent with common disclosure control rules
#'
#' @returns
#' A tibble with the same rows as `df_raw`, but with:
#' - updated `value_suppressed` flags
#' - suppressed counts replaced with `NA_integer_` in `value`
#' - a new column `count_suppressed` indicating whether any count in the
#'   `metric_block` was suppressed
#'
#' @examples
#' \dontrun{
#' df_clean <- suppress_counts(df_raw)
#' }
suppress_counts <- function(df_raw, suppression_threshold = 6L) {
  df_raw |>
    # ensure counts are suppressed
    dplyr::mutate(
      .by = c(place, metric_block, demographic_type, demographic_value),

      # precompute whether this row should be suppressed
      is_small_count = (value_type %in%
        c("count", "patients") &
        value < suppression_threshold) |
        is.na(value),

      # update suppression flag
      value_suppressed = value_suppressed | is_small_count,

      # suppress the value itself
      value = dplyr::if_else(
        condition = is_small_count,
        # true = NA_character_,
        true = NA_real_,
        false = value
      ),

      # flag the entire block if any row was suppressed
      count_suppressed = any(value_suppressed)
    ) |>
    dplyr::select(-is_small_count)
}

#' Prepare key columns for filtering and time-based operations
#'
#' @description
#' Ensures that two commonly-used columns in the dashboard are stored in the
#' most appropriate formats for efficient filtering and display:
#' - `place` is converted to a factor with levels sorted alphabetically
#' - `month_zoo` is coerced to a `zoo::yearmon` object for reliable
#'   month-based comparisons and ordering
#'
#' This preprocessing step is useful when the dataset is read from a pin or
#' external source where column types may not be preserved consistently.
#'
#' @details
#' Converting `place` to a factor:
#' - stabilises the ordering of choices in `selectizeInput()`
#' - avoids repeated sorting inside reactives
#' - ensures consistent behaviour when filtering by place
#'
#' Converting `month_zoo` to `yearmon`:
#' - guarantees correct chronological ordering
#' - avoids issues where the column is read as character or numeric
#' - ensures comparability with downstream time-based operations
#'
#' @param df_raw A tibble containing metric data
#'
#' @returns
#' A tibble with the same rows as `df_raw`, but with:
#' - `place` stored as a factor with sorted levels
#' - `month_zoo` stored as `zoo::yearmon` object
#'
#' @examples
#' \dontrun{
#' df_clean <- factorise_columns(df_raw)
#' }
factorise_columns <- function(df_raw) {
  df_raw |>
    dplyr::mutate(
      place = place |> factor(levels = sort(unique(place))),
      month_zoo = month_zoo |> zoo::as.yearmon()
    )
}

#' Add active engagement flag to the dataset
#'
#' @description
#' Derives monthly engagement measures for each Place and joins them back to
#' the input dataset.
#'
#' Engagement is determined using metric `P1` records where:
#' - `demographic_type == "Total"`
#' - `value_type == "count"`
#'
#' For each unique Place-month combination, the function creates:
#' - `flag_actively_engaged` logical indicator denoting whether the reported
#'   P1 cohort size is non-missing and greater than zero.
#' - `engagement_num` the reported P1 count for the Place-month
#'
#' These derived variables are then left-joined back onto the original dataset
#' using `place` and `month`.
#'
#' @param df A data frame containing NNHIP metrics. Must contain at least the
#' columns:
#' - `place`, `month`, `metric_id`, `demographic_type`, `value_type`, `value`
#'
#' @details
#' The engagement summary is calculated from a filtered subset of the input
#' data and then merged back to all records using a left-join. As a result,
#' every metric recorded for a given Place-Month receives the same engagement
#' values.
#'
#' @returns Tibble
#'
#' @examples
#' df <- add_active_engagement_columns(df)
add_active_engagement_columns <- function(df) {
  # get a summary of engagement for each place-month
  df_engagement <-
    df |>
    dplyr::filter(
      metric_id == "P1",
      demographic_type == "Total",
      value_type == "count"
    ) |>
    dplyr::distinct(place, month, value) |>
    dplyr::mutate(
      # flag if the place-month is actively engaged with its cohort
      flag_actively_engaged = dplyr::case_when(
        !is.na(value) | value > 0 ~ TRUE,
        .default = FALSE
      ),

      # record the number of people engaged this month
      engagement_num = value
    ) |>
    # select the minimum output
    dplyr::select(c(
      place,
      month,
      flag_actively_engaged,
      engagement_num
    ))

  # left-join the engagement columns to df
  df <-
    df |>
    dplyr::left_join(
      y = df_engagement,
      by = dplyr::join_by(x$place == y$place, x$month == y$month)
    )
}

#' Add data quality flags to the dataset
#'
#' @description
#' Assesses the completeness and validity of submitted denominator data for
#' each Place and derives a composite data quality flag.
#'
#' A Place is considered to have high-quality data when:
#' - it has submitted data in all reporting periods, allowing for one missing
#'   month
#' - every submitted month contains at least one denominator value greater
#'   than zero
#'
#' The assessment is based only records where:
#' - `demographic_value == "Total"`
#' - `value_type == "count"`
#'
#' Three flags are generated:
#' - `flag_place_submission_completeness` logical indicator showing whether a
#'   Place has submitted data for at least `N - 1` reporting months, where `N`
#'   is the total number of months in the dataset.
#' - `flag_place_month_has_data` logical indicator showing whether a given
#'   Place-month contains at least one denominator value greater than zero.
#' - `flag_high_dq` logical indicator showing whether both data quality
#'   criteria are met at Place level.
#'
#' The flags are calculated at Place-month level and then left-joined back to
#' the original dataset so that all records for a given Place-month inherit the
#' same data quality indicators.
#'
#' @param df A data frame
#'
#' @returns A data frame containing all the original columns plus:
#' - `flag_place_submission_completeness` place-level submission flag
#' - `flag_place_month_has_data` place-month denominator validity flag
#' - `flag_high_dq` overall place-level data quality flag. Places not represented
#'   in the assessment subset are assigned `FALSE`.
#'
#' @details
#' Data quality is assessed using denominator records only.
#'
#' @export
add_data_quality_flag <- function(df) {
  # flag Places that meet 'good quality data' flag -------------------------
  # 1. submissions >= months - 1
  # 2. every submitted month contains at least one denominator > 0

  # count the number of months in the data
  n_months <- dplyr::n_distinct(df$month, na.rm = TRUE)

  # calculate the dq flags
  df_dq_flag <-
    df |>
    dplyr::filter(
      demographic_value == "Total", # limit to the 'total' measures
      value_type == "count", # limit to denominators
    ) |>
    # flag Places that have submitted each month (with 1 month leeway)
    dplyr::mutate(
      flag_place_submission_completeness = dplyr::n_distinct(month) >=
        n_months - 1,
      .by = place
    ) |>
    # flag if each Place:month has at least one non-null denominator (i.e. actual data)
    dplyr::mutate(
      flag_place_month_has_data = any(
        dplyr::coalesce(value, 0) > 0,
        na.rm = TRUE
      ),
      .by = c(place, month)
    ) |>
    # flag the whole Place if meets both component criteria
    dplyr::mutate(
      flag_high_dq = all(flag_place_submission_completeness) &
        all(flag_place_month_has_data),
      .by = place
    ) |>
    # limit to essential fields and distinct
    dplyr::distinct(
      place,
      month,
      flag_place_submission_completeness,
      flag_place_month_has_data,
      flag_high_dq
    )

  # add the flags to the outgoing tibble
  df_out <-
    df |>
    dplyr::left_join(
      y = df_dq_flag,
      by = c("place", "month")
    ) |>
    # catch any places which were removed by filters
    tidyr::replace_na(list(flag_high_dq = FALSE))

  return(df_out)
}

# General functions -----------------------------------------------------------

#' Summarise average metric values for a given place
#'
#' @description
#' This function computes dashboard-ready average values for a specified place.
#' For outcome metrics, the function calculates an average rate per 1000 based
#' on the summed numerator and denominator. For the process metric P1, it
#' returns the mean number of patients.
#'
#' @param df A tibble of metric data.
#' @param selected_place A character string specifying the place.
#'
#' @returns A tibble containing average (year-to-date) values for outcome metrics.
#'
#' @examples
#' \dontrun{
#' summarise_averages(
#'   df = df,
#'   selected_place = "West Essex"
#' )
#' }
summarise_averages <- function(df, selected_place = NULL) {
  # get the names of the metrics
  df_metric_names <- get_metric_names(df = df, include_p1 = TRUE)

  # filter to total breakdown and remove pre-calculated rates
  df_temp <-
    df |>
    dplyr::filter(metric_id != "P1", demographic_type == "Total") |>
    # handle suppressed `counts` - we need at least an estimate of the number
    # of people in order to correctly work out the average rate
    dplyr::mutate(
      rate_block = value[value_type == "rate_per_1000"],
      patients_block = value[value_type == "patients"],
      value = dplyr::case_when(
        value_suppressed & value_type == "count" ~
          (rate_block / 1000) * patients_block,
        .default = value
      ),
      .by = c(place, month_zoo, metric_block)
    ) |>
    # remove the newly created fields
    dplyr::select(-c(rate_block, patients_block, value_suppressed)) |>
    # filter out pre-calculated rates
    dplyr::filter(value_type != "rate_per_1000") |>
    # include records for P1 (these don't have a rate so don't need above process)
    dplyr::bind_rows(
      df |> dplyr::filter(metric_id == "P1", demographic_type == "Total")
    )

  # if a place is selected then filter to that place
  if (!is.null(selected_place)) {
    df_temp <-
      df_temp |>
      dplyr::filter(place == selected_place)
  }

  # outcome metrics: compute rate_per_1000 from summed numerator + denominator
  df_outcomes <-
    df_temp |>
    dplyr::filter(metric_id != "P1") |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(metric_id, metric_block, value_type)
    ) |>
    # work out the rate
    tidyr::pivot_wider(
      names_from = value_type,
      values_from = value
    ) |>
    dplyr::mutate(rate_per_1000 = (count / patients) * 1000) |>
    # collapse back to value_type | value columns
    tidyr::pivot_longer(
      cols = c(patients, count, rate_per_1000),
      names_to = "value_type",
      values_to = "value"
    ) |>
    # remove numerator and denominator from all outcome measures
    dplyr::filter(value_type == "rate_per_1000")

  # process metric P1: average number of patients
  df_process <-
    df_temp |>
    dplyr::filter(
      metric_id == "P1",
      value_type == "count"
    ) |>
    # summarise for the average
    dplyr::summarise(
      value = mean(value, na.rm = TRUE),
      .by = c(metric_id, metric_block, value_type)
    )

  # combine rows together
  df_combined <- dplyr::bind_rows(df_outcomes, df_process)

  # reconstruct the return df
  df_return <-
    df_metric_names |>
    dplyr::left_join(
      y = df_combined,
      by = dplyr::join_by(x$metric_block == y$metric_block)
    )

  return(df_return)
}


#' Render a value with an up, down or neutral arrow for reactable tables
#'
#' @description
#' This helper function formats numeric values for use in a {reactable} column
#' by prepending an arrow icon that indicates the direction of change. Positive
#' values display an upward arrow, negative values display a downward arrow,
#' and zero values display a neutral dash. All icons are styled using the
#' colour code {#686f73}.
#'
#' The function returns HTML suitable for use inside a `colDef()` with
#' `html = TRUE`.
#'
#' @param value A numeric value to be formatted. May be positive, negative or `NA`. `NA` values return an empty string.
#'
#' @returns A HTML string containing an arrow icon and the formatted numeric value, intended for use in side a {reactable} cell.
#'
#' @examples
#' \dontrun{
#' reactable::reactable(
#'   data.frame(month_diff = c(-2.3, 0, 1.7)),
#'   columns = list(
#'     month_diff = reactable::colDef(
#'       html = TRUE,
#'       cell = arrow_cell
#'     )
#'   )
#' )
#' }
arrow_cell <- function(value) {
  if (is.na(value)) {
    return("")
  }

  arrow <- if (value > 0) {
    "<span style='color:#f9bf07'>&#9650;</span>" # up arrow
  } else if (value < 0) {
    "<span style='color:#5881c1'>&#9660;</span>" # down arrow
  } else {
    "<span style='color:#686f73'>&#8213;</span>" # neutral dash
  }

  htmltools::HTML(
    paste0(sprintf("%.1f", value), " ", arrow)
  )
}


#' Extract sparkline-ready trend data for a selected place
#'
#' @description
#' This function filters a metric dataset for a given place and returns sparkline-ready trend data. It keeps onlyl rows representing the *Total* breakdown and applies metric-specific measure rules:
#' - for metric `"P1"`, only rows where `value_type == "patients"` are included
#' - for all other metrics, only rows where `value_type == "rate_per_1000"` are included
#'
#' The filtered data is ordered by `month_zoo` and summarised into a list-column containing the time-ordered values for each metric.
#'
#' @param df A tibble of metric data.
#' @param selected_place A character string specifying the place.
#'
#' @returns A tibble for each metric containing metric details and the trendline list-column.
#'
#' @examples
#' \dontrun{
#' get_sparkline_data(
#'   df = df,
#'   selected_place = "West Essex"
#' )
#' }
get_sparkline_data <- function(df, selected_place) {
  df |>
    dplyr::filter(
      place == selected_place,
      demographic_type == "Total",
      dplyr::when_any(
        (metric_id == "P1" & value_type == "count"),
        (metric_id != "P1" & value_type == "rate_per_1000")
      )
    ) |>
    dplyr::select(
      metric_id,
      metric_block,
      metric,
      value_type,
      month_zoo,
      value
    ) |>
    # fill in missing trendline data with zeroes to avoid issues with
    # {reactable} and {reactablefmtr} not displaying the whole table
    dplyr::mutate(
      value = dplyr::case_when(
        (metric_id == "P1" & value_type == "count" & is.na(value)) ~ 0L,
        .default = value
      )
    ) |>
    dplyr::summarise(
      trendline = list(value[order(month_zoo)]),
      .by = c(metric_block, metric_id, metric, value_type)
    )
}

#' Extract the list of available metric names
#'
#' @description
#' Returns a tibble containing the distinct metric names available in the
#' dataset. By default, this excludes metric `"P1"` (a count-only metric),
#' but it can be included if required.
#'
#' @param df A tibble containing metric data.
#' @param include_p1 Logical; if `FALSE` (default), metric `"P1"` is excluded from the returned list
#'
#' @returns A tibble with one row per metric, containing:
#' - `metric_block`: the metric identifier
#' - `metric_details`: the human-readable metric name
#'
#' @examples
#' \dontrun{
#' get_metric_names(df_metrics)
#' get_metric_names(df_metrics, include_p1 = TRUE)
#' }
get_metric_names <- function(df, include_p1 = FALSE) {
  # get the metric names as a separate tibble
  df_metric_names <- df |> dplyr::distinct(metric_block, metric, metric_id)

  # exclude metric P1 unless specified
  if (!include_p1) {
    df_metric_names <- df_metric_names |> dplyr::filter_out(metric_id == "P1")
  }

  # remove metric_id
  df_metric_names <- df_metric_names |> dplyr::select(-metric_id)

  return(df_metric_names)
}

#' Display an issues log as a reactable table
#'
#' @description
#' Creates an interactive `{reactable}` table for viewing an issues log. The
#' function formats the reporting month, removes internal metadata columns and
#' applies column-level definitions suitable for long-form text fields
#' containing markdown.
#'
#' @param df_issues A data frame containing the issues log
#'
#' @returns
#' A `{reactable}` widget representing the formatted issues log
display_issueslog <- function(df_issues) {
  # process the data a little bit
  df_issues <-
    df_issues |>
    dplyr::mutate(month = format(month, format = "%Y-%m")) |>
    # dplyr::select(-dplyr::any_of(c("date", "logged_by")))
    dplyr::select(dplyr::any_of(c(
      "month",
      "event_type",
      "place_affected",
      "description",
      "impact",
      "resolution_action_taken",
      "status"
    )))

  table <-
    reactable::reactable(
      data = df_issues,
      # defaultPageSize = 4,
      wrap = TRUE,
      sortable = TRUE,
      resizable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      defaultColDef = reactable::colDef(html = TRUE),
      columns = list(
        month = reactable::colDef(
          name = "Reporting month",
          minWidth = 100
        ),

        event_type = reactable::colDef(
          name = "Event type",
          minWidth = 120
        ),

        place_affected = reactable::colDef(
          name = "Place affected",
          minWidth = 120
        ),

        description = reactable::colDef(
          name = "Description",
          minWidth = 350,
          html = TRUE,
          cell = function(value) htmltools::includeMarkdown(value)
        ),

        impact = reactable::colDef(
          name = "Impact",
          minWidth = 300,
          html = TRUE,
          cell = function(value) htmltools::includeMarkdown(value)
        ),

        resolution_action_taken = reactable::colDef(
          name = "Resolution / Action taken",
          minWidth = 300,
          html = TRUE,
          cell = function(value) htmltools::includeMarkdown(value)
        ),

        status = reactable::colDef(
          name = "Status",
          minWidth = 100,
          align = "center"
        )
      ),
      theme = reactable::reactableTheme(
        style = list(fontFamily = "Roboto, Arial, sans-serif")
      )
    )

  return(table)
}

# Place-based views -----------------------------------------------------------

#' Extract dashboard-ready metric summary for a given place and month
#'
#' @description
#' This function filters a large metric dataset to return the subset of rows
#' required for a dashboard view. It selects the data for a specified month
#' and place, restricts results to the "Total" breakdown and applies
#' metric-specific rules to retain only the appropriate measure (e.g., patients
#' for P1, rate_per_1000 for all other metrics).
#'
#' @param df A tibble or data frame containing metric data.
#' @param selected_month A zoo::yearmon identifying the month to filter data for
#' @param selected_place A character string specifying the place to filter data for
#'
#' @returns A tibble containing the filtered subset of rows suitable for use in dashboard summaries
#'
#' @examples
#' \dontrun{
#' get_place_month_summary(
#'   df = df,
#'   selected_month = zoo::as.yearmon("2026-01"),
#'   selected_place = "West Essex"
#' )
#' }
#' @noRd
get_place_month_summary <- function(df, selected_month, selected_place = NULL) {
  df_return <-
    df |>
    dplyr::filter(
      month_zoo == selected_month,
      place == selected_place,
      demographic_type == "Total",
      dplyr::when_any(
        (metric_id == "P1" & value_type == "count"),
        (metric_id != "P1" & value_type == "rate_per_1000")
      )
    ) |>
    # fill in any NA values for P1 (e.g. Portsmouth in Jan 2026)
    dplyr::mutate(
      value = dplyr::case_when(
        (metric_id == "P1" & value_type == "count" & is.na(value)) ~ 0L,
        .default = value
      )
    )

  # return the result
  return(df_return)
}


#' Prepare combined dashboard data for display
#'
#' @description
#' This function assembles all data required for the dashboard view by
#' retrieving and combining:
#' - the selected place's values for the latest month
#' - the selected place's values for the previous month
#' - average values for the selected place across all months
#' - sparkline trendline data for each metric
#'
#' It merges these components into a single data frame containing current
#' month values, previous month values, month-on-month differencees, averages,
#' differences from average and a list-column of trendline values. The
#' resulting data frame is designed for use in dashboard tables such as
#' those produced by {reactable}.
#'
#' @param df A tibble of metric data.
#' @param selected_place A character string specifying the place.
#' @param month_latest A zoo::yearmon identifying the 'current' month
#' @param month_prev A zoo::yearmon identifying the 'previous' month
#'
#' @returns A data frame containing one row per metric with the following
#' columns:
#' - `metric_details` - descriptive metric label
#' - `month_current` - value for the latest month
#' - `month_previous` - value for the previous month
#' - `month_diff` - difference between current and previous month
#' - `average` - long-term average value for the metric
#' - `average_diff` - difference between current value and average
#' - `trendline` - list-column of ordered values for sparkline charts
#'
#' @details
#' This function acts as a data orchestrator for the dashboard. It relies
#' on:
#' - `get_place_month_summary()` to extract month-specific values,
#' - `summarise_averages()` to compute long-term averages,
#' - `get_sparkline_data()` to generate sparkline-ready trend data
#'
#' Joins are performed on `metric_details`, and differences are computed
#' directly after each join step.
#'
#' @examples
get_dashboard_data <- function(df, month_latest, month_prev, place_selected) {
  # get dashboard data for current month
  df_dash_month_curr <- get_place_month_summary(
    df = df,
    selected_month = month_latest,
    selected_place = place_selected
  )

  # get dashboard data for the previous month
  df_dash_month_prev <- get_place_month_summary(
    df = df,
    selected_month = month_prev,
    selected_place = place_selected
  )

  # get average dashboard data
  df_dash_average <- summarise_averages(
    df = df,
    selected_place = place_selected
  )

  # get trendline data for the sparkline
  df_trendline <- get_sparkline_data(
    df = df,
    selected_place = place_selected
  )

  # combine the data
  df_dashboard <-
    df_dash_month_curr |>
    dplyr::select(metric_block, metric, month_current = value) |>
    # add in previous month's values and work out the difference
    dplyr::left_join(
      y = df_dash_month_prev |>
        dplyr::select(metric_block, month_previous = value),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    dplyr::mutate(
      month_diff = round(month_current, digits = 1) -
        round(month_previous, digits = 1)
    ) |>
    # add in average values
    dplyr::left_join(
      y = df_dash_average |>
        dplyr::select(metric_block, average = value),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    dplyr::mutate(
      average_diff = round(month_current, digits = 1) -
        round(average, digits = 1)
    ) |>
    # add in trendline
    dplyr::left_join(
      y = df_trendline |>
        dplyr::select(metric_block, trendline),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    dplyr::select(-metric_block)

  return(df_dashboard)
}

#' Display a dashboard-style reactable view of metric data
#'
#' @description
#' This function generates an interactive dashboard table using {reactable}
#' and {reactablefmtr}. It retrieves pre-processed dashboard data via
#' `get_dashboard_data()` and renders a compact, styled table that includes
#' current and previous month values, differences with directional arrows,
#' averages and sparkline trendlines.
#'
#' The resulting table is intended for use in a reporting dashboard where users
#' can explore metric performance for a selected place and time period.
#'
#' @param df A tibble of metric data.
#' @param selected_place A character string specifying the place.
#' @param month_latest A zoo::yearmon identifying the 'current' month
#' @param month_prev A zoo::yearmon identifying the 'previous' month
#'
#' @returns A {reactable} table object displaying a dashboard-style view of metrics including:
#' \itemize{
#'   \item \strong{Metric name}
#'   \item \strong{Current and previous month values}
#'   \item \strong{Month-on-month difference} with directional arrows
#'   \item \strong{Average value} and difference from average
#'   \item \strong{Sparkline trendline} showing recent performance
#' }
#'
#' @details
#' The table includes several custom formatting features:
#' \itemize{
#'   \item Directional arrows for difference columns via `arrow_cell()`
#'   \item Semi-transparent right-hand border styling for visual grouping
#'   \item Sparkline trendlines generated with `reactablefmtr::react_sparkline()`
#'   \item A custom theme
#' }
#'
#' Pagination is disabled to present all metrics at once, and the table is searchable to support quick filtering.
#'
#' @examples
#' \dontrun{
#' display_dashboard(
#'   df = df,
#'   place_selected = "West Essex",
#'   month_latest = zoo::as.yearmon("2026-05")
#'   month_prev = zoo::as.yearmon("2026-04")
#' )
#' }
display_dashboard <- function(df, place_selected, month_latest, month_prev) {
  # get the data
  df_dashboard <- get_dashboard_data(
    df = df,
    month_latest = month_latest,
    month_prev = month_prev,
    place_selected = place_selected
  )

  # troubleshooting
  # test <<- df_dashboard

  # produce as a reactable table dashboard
  suppressWarnings(
    df_dashboard |>
      # dplyr::select(metric_details, value) |>
      reactable::reactable(
        pagination = FALSE,
        searchable = TRUE,
        defaultColDef = reactable::colDef(
          maxWidth = 100
        ),
        columns = list(
          metric = reactable::colDef(
            name = "Metric",
            minWidth = 250,
            maxWidth = 1000
          ),
          month_current = reactable::colDef(
            name = "This month",
            # name = month_latest |> as.character(),
            format = reactable::colFormat(digits = 1)
          ),
          month_previous = reactable::colDef(
            name = "Last month",
            format = reactable::colFormat(digits = 1)
          ),
          month_diff = reactable::colDef(
            name = "Difference",
            format = reactable::colFormat(digits = 1),
            cell = arrow_cell,
            html = TRUE,
            style = function(value) {
              list(
                borderRight = "0.5px solid #f5f6fa",
                paddingRight = "8px"
              )
            },
            headerStyle = list(
              borderRight = "0.5px solid #f5f6fa"
            )
          ),
          average = reactable::colDef(
            name = "Average",
            format = reactable::colFormat(digits = 1)
          ),
          average_diff = reactable::colDef(
            name = "Difference",
            format = reactable::colFormat(digits = 1),
            cell = arrow_cell,
            html = TRUE
          ),
          trendline = reactable::colDef(
            name = "Trend",
            minWidth = 150,
            maxWidth = 1000,
            cell = reactablefmtr::react_sparkline(
              data = df_dashboard,
              show_area = TRUE,
              line_color = "#5881c1",
              highlight_points = reactablefmtr::highlight_points(
                min = "#686f73",
                max = "#686f73"
              )
            )
          )
        ),
        theme = reactable::reactableTheme(
          style = list(
            fontFamily = "Roboto, Arial, sans-serif"
          )
        )
      )
  )
}

#' Prepare data for funnel plot visualisation
#'
#' @description
#' This function filters a dataset to a selected month and computers the
#' **Poisson-based 95% and 99% funnel plot limits** for a selected month and
#' metric.
#' It returns one row per metric with numerator, denominator, rate per 1,000,
#' Poisson confidence limits and a categorical marker indicating whether the
#' point lies inside or outside the funnel boundaries.
#'
#' @details
#' The function performs the following steps:
#'
#' **1. Filter and reshape**
#' - Keeps only rows for the selected month and the `"Total"` demographic
#' - Pivots the data wider so that `patients`, `count` and `rate_per_1000`
#'   appear on the same row for each metric.
#'
#' **2. Computes Poisson confidence limits**
#' - Calculates the *overall national rate* for each metric
#' - Computes the *expected count* under this overall rate
#' - Uses the chi-square method to derive exact Poisson 95% and 99% limits
#'   for the count
#' - Converts these limits into rates per 1,000 population
#'
#' **3. Categorise each metric**
#' - Labels each point as `"Outside 99%"`, `"Outside 95%"`, or `"Within 95%"`
#'   depending on where its rate falls relative to the funnel limits.
#'
#' @param df A tibble of metric data.
#' @param month_selected A zoo::yearmon identifying the 'current' month
#' @param metric_selected A character string specifying a metric
#'
#' @returns A data frame with one row per place with the following additional fields:
#' - numerator (`count`)
#' - denominator (`patients`)
#' - observed rate per 1,000
#' - Poisson 95% and 99% limits
#' - marker category for funnel plotting
#'
#' @examples
#' \dontrun{
#' df_funnel <- get_data_for_funnel_plot(
#'   df = my_data,
#'   month_selected = zoo::as_yearmon("2026-01"),
#'   metric_selected = "Number of new consultant-led outpatient appointments for patients in the cohort"
#' )
#' }
get_data_for_funnel_plot <- function(df, month_selected, metric_selected) {
  df_return <-
    df |>
    # exclude the metric_details column (this will adversely affect the below pivot)
    dplyr::select(-c(metric_details, value_suppressed)) |>
    # filter the data for the specified month and metric
    dplyr::filter(
      month_zoo == month_selected,
      metric == metric_selected,
      demographic_type == "Total",
      metric_id != "P1" # exclude this metric as a funnel item
    ) |>
    # pivot wider to put the numerator / denominator / rate on the same row
    tidyr::pivot_wider(
      names_from = value_type,
      values_from = value
    ) |>
    # remove records where there is no numerator data
    dplyr::filter_out(is.na(patients)) |>
    # work out some measures
    dplyr::mutate(
      .by = c(metric_block),

      # overall rate
      overall_rate = sum(count, na.rm = TRUE) / sum(patients, na.rm = TRUE),

      # expected count under the overall rate
      expected_count = overall_rate * patients,

      # Poisson limits for counts
      lower_count_95 = 0.5 * stats::qchisq(p = 0.025, df = 2 * expected_count),
      upper_count_95 = 0.5 *
        stats::qchisq(p = 0.975, df = 2 * (expected_count + 1)),

      lower_count_99 = 0.5 * stats::qchisq(p = 0.005, df = 2 * expected_count),
      upper_count_99 = 0.5 *
        stats::qchisq(p = 0.995, df = 2 * (expected_count + 1)),

      # convert to rates per 1000
      lower_95 = (lower_count_95 / patients) * 1000,
      upper_95 = (upper_count_95 / patients) * 1000,
      lower_99 = (lower_count_99 / patients) * 1000,
      upper_99 = (upper_count_99 / patients) * 1000,

      # categorise points based on their position relative to confidence limits
      marker_category = dplyr::case_when(
        # categorise (and colour) Places who were not engaged
        !flag_actively_engaged ~ "Not engaged",
        # outside 99%
        !(dplyr::between(
          x = rate_per_1000,
          left = lower_99,
          right = upper_99
        )) ~ "Outside 99%",
        # outside 95% (but within 99%)
        !(dplyr::between(
          x = rate_per_1000,
          left = lower_95,
          right = upper_95
        )) ~ "Outside 95%",
        # within 95%
        .default = "Within 95%"
      ) |>
        factor(
          levels = c("Not engaged", "Outside 99%", "Outside 95%", "Within 95%")
        ),

      # draft hover text for the points
      hover_count = dplyr::if_else(
        condition = count_suppressed,
        true = "Below 6",
        false = scales::comma(count)
      ),
      hover_patients = scales::comma(patients),
      hover_rate = scales::comma(rate_per_1000, accuracy = 0.1),
      hover_engagement = dplyr::if_else(
        condition = flag_actively_engaged,
        true = glue::glue(
          "Active caseload this month = <b>{scales::comma(engagement_num)}<b>"
        ),
        false = "Engagement status = <b>not yet engaging with target cohort<b>"
      ),
      hover_text = glue::glue(
        "<b>{place}</b><br>",
        "{hover_count} / {hover_patients}<br>",
        "Rate per 1,000 = <b>{hover_rate}</b><br>",
        "{hover_engagement}"
      )
    )

  return(df_return)
}

#' Generate a funnel plot for a selected place and metric
#'
#' @description
#' Creates an interactive {plotly} funnel plot showing observed rates, statistical control limits (95% and 99%) and highlighted marker for the selected place. The plot is designed for use in dashboards and supports hover text, custom colours and clear labelling of reference lines.
#'
#' @param df_funnel A tibble containing the processed funnel plot data. Must include the following columns:
#'   - `place`: place name
#'   - `patients`: denominator values
#'   - `rate_per_1000`: observed rate per 1000
#'   - `marker_category`: factor indicating whether the point is within or outside control limits
#'   - `upper_95`, `lower_95`, `upper_99`, `lower_99`: control limits
#'   - `overall_rate`: overall rate (used for the central line)
#'   - `hover_text`: text displayed on hover
#' @param place_selected A single place name (string) indicating which place should be highlighted in the plot
#' @param metric_selected A string describing the metric being plotted. Used to construct the plot title
#' @param month_selected A zoo::yearmon object representing the selected month. Also included n the plot title
#'
#' @returns A {plotly} object representing the funnel plot
#'
#' @details
#' The function:
#' - computes the rightmost data point to anchor text labels for the control limits
#' - Highlights the selected place with a distinct marker
#' - Draws 95% and 99% control limits and a central reference line
#' - Colours points according to whether they fall inside or outside the control limits
#' - Adds right-aligned text labels for each reference line
#' - Uses `scattergl` for improved performance with large datasets
#'
#' The plot is automatically generated using the selected metric and month in the format: `"metric_selected | month_selected"`
#'
#' @examples
#' \dontrun{
#' p <- get_funnel_plot(
#'   df_funnel = df_processed,
#'   place_selected = "Bristol (South Bristol)",
#'   metric_selected = "Number of category 1 ambulance conveyances",
#'   month_selected = zoo::as.yearmon("Mar 2027")
#' )
#' }
get_funnel_plot <- function(
  df_funnel,
  df_limits,
  place_selected,
  metric_selected,
  month_selected
) {
  # ensure the funnel data excludes NA values
  df_funnel <- df_funnel |> dplyr::filter(!is.na(rate_per_1000))

  # prepare some data ---
  # get the last data point (for labelling the limits)
  df_last <-
    df_funnel |>
    dplyr::slice_max(order_by = patients)

  # get a title for the chart (ensure it fits in the plot area)
  str_title <- glue::glue("{metric_selected} | {month_selected}") |>
    as.character() |>
    stringr::str_wrap(width = 100) |>
    stringr::str_replace_all(pattern = "\n", replacement = "<br>")

  # get data for the selected place
  df_place <-
    df_funnel |>
    dplyr::filter(place == place_selected)

  # # compute the expected counts using the overall rate
  overall_rate <- df_funnel$overall_rate |> unique()

  # prepare formatting options ---
  colour_95_limit <- list(
    color = adjustcolor(col = "#959595", alpha.f = 0.5),
    width = 2
  )
  colour_99_limit <- list(
    color = adjustcolor(col = "#959595", alpha.f = 0.9),
    width = 2
  )
  colour_central <- list(
    color = adjustcolor(col = "#959595", alpha.f = 1),
    width = 2
  )
  colour_outside_99 <- adjustcolor(col = "#5881c1", red.f = 2.5)
  colour_outside_95 <- adjustcolor(col = "#5881c1", red.f = 2.0)
  colour_within_95 <- "#5881c1"
  colour_not_engaged <- "#686f73"
  marker_colours <- c(
    "Outside 99%" = colour_outside_99,
    "Outside 95%" = colour_outside_95,
    "Within 95%" = colour_within_95,
    "Not engaged" = colour_not_engaged
  )

  # define a list of limits
  limit_lines <- list(
    upper_99 = list(
      var = ~upper_99,
      name = "99% limit",
      line = colour_99_limit
    ),
    lower_99 = list(
      var = ~lower_99,
      name = "99% limit",
      line = colour_99_limit
    ),
    upper_95 = list(
      var = ~upper_95,
      name = "95% limit",
      line = colour_95_limit
    ),
    lower_95 = list(
      var = ~lower_95,
      name = "95% limit",
      line = colour_95_limit
    ),
    central = list(
      var = ~ overall_rate * 1000,
      name = "Reference rate",
      line = colour_central
    )
  )

  # define text labels
  labels <- list(
    upper_99 = list(var = ~upper_99, txt = "99% limit"),
    lower_99 = list(var = ~lower_99, txt = "99% limit"),
    upper_95 = list(var = ~upper_95, txt = "95% limit"),
    lower_95 = list(var = ~lower_95, txt = "95% limit"),
    central = list(var = ~ overall_rate * 1000, txt = "Central")
  )

  # plot the markers
  p <- plotly::plot_ly(
    data = df_funnel |> dplyr::filter(place != place_selected),
    x = ~patients,
    y = ~rate_per_1000,
    type = "scattergl",
    mode = "markers",
    color = ~marker_category,
    colors = marker_colours,
    marker = list(size = 14, line = list(color = "#fff", width = 2)),
    hoverinfo = "text",
    text = ~hover_text
  )

  # add 99%, 95% and central lines
  for (ln in limit_lines) {
    p <-
      p |>
      plotly::add_lines(
        # data = df_funnel,
        data = df_limits,
        x = ~patients,
        y = ln$var,
        name = ln$name,
        line = ln$line,
        type = "scatter",
        hoverinfo = "skip",
        inherit = FALSE
      )
  }

  # add in text labels
  for (lab in labels) {
    p <-
      p |>
      plotly::add_text(
        data = df_last,
        x = ~patients,
        y = lab$var,
        text = lab$txt,
        textposition = "right",
        hoverinfo = "skip",
        cliponaxis = FALSE,
        textfont = list(color = "#2c2825"),
        mode = "text",
        inherit = FALSE
      )
  }

  # add the selected place marker
  p <-
    p |>
    plotly::add_markers(
      data = df_place,
      name = "Selected place",
      mode = "markers",
      marker = list(
        size = 18,
        color = "#f9bd07",
        line = list(
          color = ~marker_category,
          colors = marker_colours,
          width = 4
        )
      ),
      hoverinfo = "text",
      text = ~hover_text
    )

  # add the layout
  p <-
    p |>
    plotly::layout(
      xaxis = list(
        title = "Patients",
        separatethousands = TRUE,
        zeroline = FALSE
      ),
      yaxis = list(
        title = "Rate per 1,000",
        zeroline = FALSE
      ),
      title = list(text = str_title),
      font = list(family = "Roboto, Arial, sans-serif", size = 16),
      showlegend = FALSE,
      margin = list(l = 40, r = 40, t = 100, b = 60)
    ) |>
    plotly::config(displaylogo = FALSE)

  # return the plot
  return(p)
}

#' Compute funnel plot control limits
#'
#' @description
#' This function generate the 95% and 99% control limits used in a funnel plot
#' for rate-based indicators. It takes a dataset containing the number of
#' patients (denominator) and the overall rate for the indicator and returns a
#' smoothed set of control-limit curves across the observed range of patient
#' counts.
#'
#' The limits are calculated using Poisson-based confidence intervals for the
#' expected number of events at each value of the denominator. These are then
#' converted into rates per 1,000 to align with the funnel plot scale.
#'
#' @param df_funnel A tibble containing the processed funnel plot data.
#' Must include the following columns:
#'   - `patients`: the denominator for each unit (e.g., Place size)
#'   - `overall_rate`: the overall event rate (as a proportion), identical for all
#'
#' @returns A tibble with 400 rows containing:
#'   - `patients`: a sequence spanning the observd range of denominators
#'   - `expected`: expected event count at each denominator
#'   - `lower_95`, `upper_95`: 95% Poisson control limits (per 1,000)
#'   - `lower_99`, `upper_99`: 99% Poisson control limits (per 1,000)
#'   - `central`: the overall rate expressed per 1,000
#'
#' @details
#' The function:
#' 1. Extracts the overall rate from the input data
#' 2. Creates a smooth sequence of denominators (n = 400) across the observed
#'    range
#' 3. Computes expected counts as `patients * overall_rate`
#' 4. Applies Poisson-based confidence interval formulas using chi-square
#'    quantiles to derive 95% and 99% limits
#' 5. Converts limits into rates per 1,000 to match the funnel plot scale
#'
#' These limits can be plotted as smooth curves behind observed data points to
#' identify statistically significant outliers.
#'
#' @examples
#' \dontrun{
#' limits <- computer_funnel_limits(df_funnel)
#' }
compute_funnel_limits <- function(df_funnel) {
  # get the overall rate
  overall_rate <- df_funnel$overall_rate |> unique()

  # create smooth lmits for the 99% and 95% limit lines
  df_limits <- tibble::tibble(
    patients = seq(
      from = min(df_funnel$patients, na.rm = TRUE),
      to = max(df_funnel$patients, na.rm = TRUE),
      length.out = 400
    )
  ) |>
    dplyr::mutate(
      expected = patients * overall_rate,
      # Poisson limits for expected counts
      lower_95 = 0.5 *
        stats::qchisq(p = 0.025, df = 2 * expected) /
        patients *
        1000,
      upper_95 = 0.5 *
        stats::qchisq(p = 0.975, df = 2 * (expected + 1)) /
        patients *
        1000,

      lower_99 = 0.5 *
        stats::qchisq(p = 0.005, df = 2 * expected) /
        patients *
        1000,
      upper_99 = 0.5 *
        stats::qchisq(p = 0.995, df = 2 * (expected + 1)) /
        patients *
        1000,

      central = overall_rate * 1000
    )
}

#' Build the place engagement table data
#'
#' @description
#' This function prepares the dataset required for the place-level engagement table in the dashboard. It produces one row per place, containing:
#' - `cohort_size` - the most recent estimate of the number of patients in the target cohort (value_type = "patients", demographic_type = "Total")
#' - monthly engagement counts (metric P1), pivoted wide so that each month appears as a separate column.
#' - `engagement_rate` - the proportion of the cohort engaged in the most recent month, calculated as:
#'
#' engagement_num / patients_latest
#'
#' where:
#' - `patients_latest` is the maximum reported patient count in the latest month for each place (taken across all metrics that report it).
#' - `engagement_num` is the P1 engagement count for the latest month. If a place has only missing values for P1, the numerator is treated as 0.
#'
#' @param df A tibble of metric data.
#'
#' @returns A tibble with one row per place and columns:
#' - `place`,
#' - `cohort_size`,
#' - monthly engagement counts
#' - `engagement_rate`
#'
#' @examples
#' \dontrun{
#' engagement_table <- get_data_for_engagement_table(df = df)
#' }
get_data_for_engagement_table <- function(df) {
  # get the cohort size (most recent month)
  part1_cohort <-
    df |>
    dplyr::filter(
      demographic_type == "Total",
      value_type == "patients",
      !is.na(value)
    ) |>
    dplyr::group_by(place) |>
    dplyr::filter(month_zoo == max(month_zoo, na.rm = TRUE)) |>
    dplyr::summarise(cohort_size = max(value, na.rm = TRUE), .groups = "drop")

  # get the number of people engaged each month
  part2_engagement_month <-
    df |>
    dplyr::filter(metric_id == "P1", demographic_type == "Total") |>
    dplyr::distinct(place, month_zoo, value) |>
    tidyr::pivot_wider(
      names_from = month_zoo,
      values_from = value
    )

  # get the engagement rate for the latest month
  # start with the denominator (latest values for the cohort)
  part3_engagement_rate_denom <-
    df |>
    # keep only rows that can contribute to the denominator
    dplyr::filter(
      demographic_type == "Total",
      value_type == "patients",
      !is.na(value)
    ) |>
    # get the latest month per place
    dplyr::group_by(place) |>
    dplyr::filter(month_zoo == max(month_zoo, na.rm = TRUE)) |>
    # take the most reliable denominator (max value)
    dplyr::summarise(
      patients_latest = max(value, na.rm = TRUE),
      .groups = "drop"
    )

  # next is the engaged proportion (latest values per place)
  part3_engagement_rate_num <-
    df |>
    # keep only rows that can contribute to the numerator
    dplyr::filter(metric_id == "P1", demographic_type == "Total") |>
    # get the latest month per place
    dplyr::group_by(place) |>
    dplyr::filter(month_zoo == max(month_zoo, na.rm = TRUE)) |>
    dplyr::summarise(
      engagement_num = max(tidyr::replace_na(value, 0)),
      .groups = "drop"
    )

  # join these together and work out the rate
  part3_engagement_rate <-
    dplyr::left_join(
      x = part3_engagement_rate_denom,
      y = part3_engagement_rate_num,
      by = dplyr::join_by(x$place == y$place)
    ) |>
    dplyr::mutate(engagement_rate = engagement_num / patients_latest) |>
    dplyr::select(place, engagement_rate)

  # finally add a dq flag
  part4_dq_flag <-
    df |>
    dplyr::distinct(place, dq = flag_high_dq) |>
    dplyr::mutate(
      dq = dplyr::if_else(
        condition = dq,
        true = "⭐",
        false = ""
      )
    )

  # combine the components to the output
  tibble::tibble(place = expected_places) |>
    # add in the cohort size
    dplyr::left_join(
      y = part1_cohort,
      by = dplyr::join_by(x$place == y$place)
    ) |>
    # add in monthly engagement rate
    dplyr::left_join(
      y = part2_engagement_month,
      by = dplyr::join_by(x$place == y$place)
    ) |>
    # add in latest engagement rate
    dplyr::left_join(
      y = part3_engagement_rate,
      by = dplyr::join_by(x$place == y$place)
    ) |>
    # add in the data quality flag
    dplyr::left_join(
      y = part4_dq_flag,
      by = dplyr::join_by(x$place == y$place)
    ) |>
    dplyr::relocate(dq, .before = place)
}

#' Render the place-level engagement reactable table
#'
#' @description
#' This function creates an interactive {reactable} table for displaying
#' place-level engagement data. It is designed for use in the dashboard and
#' includes several usability enhancements:
#' - **Sticky header row** - remains visible when scrolling vertically
#' - **Sticky left column** - the `place` column stays fixed when scrolling
#'   horizontally across many month columns
#' - **Automatic numeric formatting** - all numeric columns (including month
#'   columns and cohort sizes) are right-aligned, formatted as integers and
#'   constrained to a reasonable maximum width.
#' - **Percentage formatting** - the `engagement_rate` column is displayed as
#'   a percentage with one decimal place
#' - **Horizontal scrolling** - enabled via `fullWidth = FALSE`, ensuring wide
#'   tables remain readable
#'
#' @param df A tibble of metric data.
#'
#' @returns A {reactable} widget suitable for display in a Shiny app or R
#' Markdown dashboard.
display_engagement_table <- function(df, place_highlight = NULL) {
  # get the engagement data
  df_engagement <- get_data_for_engagement_table(df = df)

  # produce the table
  df_engagement |>
    reactable::reactable(
      pagination = FALSE,
      highlight = TRUE,
      resizable = TRUE,
      wrap = FALSE,
      fullWidth = FALSE, # enables horizontal scrolling

      # highlight the row with the selected Place
      rowStyle = function(index) {
        row <- df_engagement[index, ]
        if (!is.null(place_highlight) && row$place == place_highlight) {
          list(background = "#fff3cd")
        } else {
          list()
        }
      },

      # default column behaviour
      defaultColDef = reactable::colDef(
        align = "right",
        format = reactable::colFormat(digits = 0, separators = TRUE),
        minWidth = 90,
        maxWidth = 100
      ),

      # column formating
      columns = list(
        dq = reactable::colDef(
          sticky = "left",
          header = "DQ",
          maxWidth = 50
        ),

        place = reactable::colDef(
          sticky = "left",
          header = "Place",
          align = "left",
          # width = 250,
          minWidth = 180,
          maxWidth = 1000
        ),

        cohort_size = reactable::colDef(
          header = "Cohort size",
          minWidth = 110,
          maxWidth = 120
        ),

        engagement_rate = reactable::colDef(
          header = "Engagement rate",
          format = reactable::colFormat(percent = TRUE, digits = 1),
          minWidth = 150,
          maxWidth = 160,
          align = "right"
        )
      ),
      theme = reactable::reactableTheme(
        style = list(
          headerStyle = list(
            position = "sticky",
            top = 0,
            zIndex = 3,
            background = "#fff"
          ),
          fontFamily = "Roboto, Arial, sans-serif"
        )
      )
    )
}

#' Prepare wide-format data for submission-style display
#'
#' @description
#' This function filters the NNHIP dataset to a selected place and month,
#' applies suppression rules, orders demographic categories and pivots the data
#' into the wide format used in the original submission template.
#'
#' @details
#' The function performs several steps:
#' - Validates that the selected Place and month exist in the dataset
#' - Filters to the requested Place and month
#' - Applies suppression rules, converting suppressed avlues to `"*"`
#' - Orders demographic types to match the submission template
#' - Converts values to character strings for pivoting
#' - Pivots the data wider, producing one column per demographic category
#' - Reorders columns so that `Total` appears before age groups
#'
#' @param df A data frame containing the long-format NNHIP metrics
#' @param selected_place A single place name to filter for (e.g., "East Kent")
#' @param selected_month A zoo::yearmon value indicating the month to filter for
#'
#' @returns A wide-format data frame suitable for display using {gt}
#'
#' @examples
#' \dontrun{
#' get_data_for_submission_view(df, "East Kent", zoo::as.yearmon("Mar 2026"))
#' }
get_data_for_submission_view <- function(df, selected_place, selected_month) {
  # defensive checks
  df_check <- df |> dplyr::distinct(place, month_zoo)

  if (!selected_place %in% df_check$place) {
    shiny::validate(
      shiny::need(
        expr = FALSE,
        message = glue::glue("No data available for place: {selected_place}")
      )
    )
  }

  if (!selected_month %in% df_check$month_zoo) {
    shiny::validate(
      shiny::need(
        expr = FALSE,
        message = glue::glue("No data available for month: {selected_month}")
      )
    )
  }

  if (
    df_check |>
      dplyr::filter(place == selected_place, month_zoo == selected_month) |>
      nrow() ==
      0
  ) {
    shiny::validate(
      shiny::need(
        expr = FALSE,
        message = glue::glue(
          "{selected_place} doesn't have data for the month of {selected_month}"
        )
      )
    )
  }

  # produce the data
  df_return <-
    df |>

    # filter to just the selected place
    dplyr::filter(
      place == selected_place,
      month_zoo == selected_month
    ) |>

    # limit the data to essential columns
    dplyr::select(
      place,
      month_zoo,
      metric_id,
      metric_block,
      metric_type,
      demographic_type,
      demographic_value,
      value_type,
      value,
      value_suppressed,
      metric
    ) |>

    # convert some data
    dplyr::mutate(
      # re-create the ordering
      demographic_type = factor(
        x = demographic_type,
        levels = c(
          "Total",
          "Age Group",
          "Ethnic Group",
          "Deprivation Quintile"
        )
      ),
      # round rates to two digits
      value = round(x = value, digits = 2),

      # convert values to strings (allow to be combined with '*')
      value_s = dplyr::if_else(
        condition = value_suppressed,
        true = "*",
        false = as.character(value)
      )
    ) |>
    # trim fields no longer needed
    dplyr::select(-c(value_suppressed, value)) |>

    # pivot the data wider
    dplyr::arrange(demographic_type) |>
    tidyr::pivot_wider(
      names_from = c(demographic_type, demographic_value),
      values_from = value_s
    ) |>

    # prepare for output
    dplyr::arrange(
      place,
      month_zoo,
      metric_block,
      value_type
    )
  # |>
  # dplyr::relocate(Total_Total, .before = `Age Group_18-19`)

  if (all(c("Total_Total", "Age Group_18-19") %in% names(df_return))) {
    df_return <- dplyr::relocate(
      df_return,
      Total_Total,
      .before = `Age Group_18-19`
    )
  }
  # return the result
  return(df_return)
}

#' Display a submission-style table using {gt}
#'
#' @description
#' This function takes the wide-format output from
#' `get_data_for_submission_view()` and renders it as a formatted {gt} table that
#' visually resembles the original NNHIP submission spreadsheet.
#'
#' @details
#' The table includes:
#' - Row groups based on the metric description
#' - Stub labels based on {value_type}
#' - Column spanners for age, ethnicity and deprivation categories
#' - Suppression indicators and compact value-type labels (N/D/R)
#' - A wide layout suitable for horizontal scrolling in Shiny
#'
#' @param df A wide-format data frame produced by `get_data_for_submission_view()`
#' @param selected_place A character string used as the table title
#' @param selected_month A character or {yearmon} value used as the subtitle
#'
#' @returns A {gt} table object
#'
#' @examples
#' \dontrun{
#' df_wide <- get_data_for_submission(df, "East Kent", zoo::as.yearmon("Mar 2026"))
#' display_submission_view_table(df_wide, "East Kent", "Mar 2026")
#' }
display_submission_view_table <- function(df, selected_place, selected_month) {
  # produce the formatted table
  t <-
    df |>
    gt::gt(
      groupname_col = "metric",
      row_group_as_column = TRUE,
      rowname_col = "value_type"
    ) |>
    # sort out the columns
    gt::cols_label(Total_Total = "Total") |>
    gt::tab_spanner_delim(
      columns = c(`Age Group_18-19`:`Deprivation Quintile_Not known`),
      delim = "_"
    ) |>
    gt::cols_hide(
      columns = c(place, month_zoo, metric_block, metric_id, metric_type)
    ) |>
    # try to give the metric description enough space
    # (not likely as very wide table, but doing anyway)
    gt::cols_width(gt::row_group() ~ gt::px(200)) |>
    # adding title and captions
    gt::tab_header(
      title = selected_place,
      subtitle = selected_month
    ) |>
    gt::tab_caption(
      caption = "'*' = Suppressed data | 'N' = numerator | 'D' = denominator | 'R' = rate per 1,000"
    ) |>
    # styling and formatting
    gt::tab_style(
      style = gt::cell_borders(
        sides = c("left"),
        color = "#dcdde1",
        weight = gt::px(2)
      ),
      locations = gt::cells_body(
        columns = c(
          `Age Group_18-19`,
          `Ethnic Group_White`,
          `Deprivation Quintile_1`
        )
      )
    ) |>
    # re-label the value types to save horizontal space
    gt::text_case_match(
      .replace = "all",
      .locations = gt::cells_stub(rows = gt::everything()),
      "count" ~ "N",
      "patients" ~ "D",
      "rate_per_1000" ~ "R"
    )

  # return the result
  return(t)
}

# National views --------------------------------------------------------------

#' Compute national monthly averages for outcome and process metrics
#'
#' @description
#' This function takes a dataset of metric values and produces a national-level
#' monthly summary. It handles outcome metrics by recomputing rates from raw
#' numerators and denominators, and it handles process metrics (specifically
#' metric `P1`) by calculating the average number of patients.
#'
#' @details
#' The function performs three main operations:
#' **1. Pre-processing**
#' - Filters the dataset to include only rows where `demographic_type == "Total"`.
#' - Removes any rows where `value_type == "rate_per_1000"` to avoid using
#'   pre-calculated rates.
#'
#' **2. Outcome metrics (all except `P1`)**
#' - Sums numerator (`count`) and denominator (`patients`) values by `metric_id`,
#'   `metric_details`, `value_type`, `month_zoo`, and `month`
#' - Reshapes the data wide to compute a fresh `rate_per_1000` using
#' `rate_per_1000 = count / patients * 1000`.
#' - Reshapes back to long format and keeps only the calculated rate.
#'
#' **3. Process metric (`P1`)**
#' - Filters to metric `P1` and value_type `patients`
#' - Computes the *mean* number of patients per month at national level
#'
#' The final output is a combined dataset containing:
#' - One row per month per outcome metric with a calculated `rate_per_1000`.
#' - One row per month for metric `P1` with the average number of patients.
#'
#' @param df A tibble or data frame containing metric data.
#'
#' @returns A tibble with national-level monthly averages and calculated
#' outcome rates. Columns include:
#' - `metric_id`,
#' - `metric_details`,
#' - `value_type`,
#' - `value`,
#' - `month_zoo`,
#' - `month`
#'
#' @examples
#' \dontrun{
#' national_monthly_averages(df)
#' }
national_monthly_averages <- function(df) {
  # filter to total breakdown and remove pre-calculated rates
  df_temp <-
    df |>
    dplyr::filter(
      demographic_type == "Total",
      value_type != "rate_per_1000" # remove pre-calculated rates
    )

  # get the metric names
  df_metric_names <- get_metric_names(df = df, include_p1 = TRUE)

  # outcome metrics: compute rate_per_1000 from summed numerator + denominator
  df_outcomes <-
    df_temp |>
    dplyr::filter(metric_id != "P1") |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      # place_count_distinct = dplyr::n_distinct(place, na.rm = TRUE),
      .by = c(metric_block, metric_id, value_type, month_zoo, month)
    ) |>
    # work out the rate
    tidyr::pivot_wider(
      names_from = value_type,
      values_from = value
    ) |>
    dplyr::mutate(rate_per_1000 = (count / patients) * 1000) |>
    # collapse back to value_type | value columns
    tidyr::pivot_longer(
      cols = c(patients, count, rate_per_1000),
      names_to = "value_type",
      values_to = "value"
    ) |>
    # remove numerator and denominator from all outcome measures
    dplyr::filter(value_type == "rate_per_1000")
  # move `place_count_distinct` after `value`
  # dplyr::relocate("place_count_distinct", .after = "value")

  # process metric P1: average number of patients
  df_process <-
    df_temp |>
    dplyr::filter(
      metric_id == "P1",
      value_type == "count"
    ) |>
    # summarise for the average
    dplyr::summarise(
      value = mean(value, na.rm = TRUE),
      .by = c(metric_block, metric_id, value_type, month_zoo, month)
    )

  # combine outcome and process rows together
  df_outcome_process <- dplyr::bind_rows(df_outcomes, df_process)

  # join the combined details to the metric name
  df_return <-
    df_metric_names |>
    dplyr::left_join(
      y = df_outcome_process,
      by = dplyr::join_by(x$metric_block == y$metric_block)
    )

  return(df_return)
}

# national_monthly_place_count <- function(df) {
#   # filter to total breakdown and remove pre-calculated rates
#   df_temp <-
#     df |>
#     dplyr::filter(
#       demographic_type == "Total",
#       value_type != "rate_per_1000" # remove pre-calculated rates
#     )

#   # get the metric names
#   df_metric_names <- get_metric_names(df = df, include_p1 = TRUE)

# }

#' Prepare national-level data for funnel plotting
#'
#' @description
#' This function filters a dataset to a selected month and computes the
#' **Poisson-based 95% and 99% funnel plot limits** for national-level *rate*
#' metrics.
#' It returns one row per metric with numerator, denominator, rate per 1,000,
#' Poisson confidence limits and a categorical marker indicating whether the
#' point lies inside or outside the funnel boundaries.
#'
#' @details
#' The function performs the following steps:
#'
#' **1. Filter and reshape**
#' - Keeps only rows for the selected month and the `"Total"` demographic
#' - Aggregates numerator and denominator values.
#' - Pivots the data wider so that `patients`, `count` and `rate_per_1000`
#'   appear on the same row for each metric.
#'
#' **2. Compute Poisson confidence limits**
#' - Calculates the *overall national rate* for each metric
#' - Computes the *expected count* under this overall rate
#' - Uses the chi-square method to derive exact Poisson 95% and 99% limits
#'   for the count
#' - Converts these limits into rates per 1,000 population
#'
#' **3. Categorise each metric**
#' - Labels each point as `"Outside 99%"`, `"Outside 95%"`, or `"Within 95%"`
#'   depending on where its rate falls relative to the funnel limits.
#'
#' @param df A tibble or data frame containing metric data.
#' @param month_selected A zoo::yearmon object indicating which month to extract for the funnel plot
#'
#' @returns A data frame with one row per metric containing:
#' - numerator (`count`)
#' - denominator (`patients`)
#' - observed rate per 1,000
#' - Poisson 95% and 99% limits
#' - marker category for funnel plotting
#'
#' @examples
#' \dontrun{
#' get_data_for_funnel_plot_national(
#'   df = df,
#'   month_selected = zoo::as.yearmon("2027-03"))
#' }
get_data_for_funnel_plot_national <- function(df, month_selected) {
  # get the metric names as a separate tibble
  df_metric_names <- get_metric_names(df = df)

  # work out the limits and categorise
  df_limits <-
    df |>
    # filter the data for the specified month and metric
    dplyr::filter(
      month_zoo == month_selected,
      demographic_type == "Total"
    ) |>
    # summarise for each metric and value_type combination
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(place, metric_block, value_type)
    ) |>
    # pivot wider to put the numerator / denominator / rate on the same row
    tidyr::pivot_wider(
      names_from = value_type,
      values_from = value
    ) |>
    # work out some value_types
    dplyr::mutate(
      .by = c(metric_block),

      # overall rate
      overall_rate = sum(count, na.rm = TRUE) / sum(patients, na.rm = TRUE),

      # expected count under the overall rate
      expected_count = overall_rate * patients,

      # Poisson limits for counts
      lower_count_95 = 0.5 * stats::qchisq(p = 0.025, df = 2 * count),
      upper_count_95 = 0.5 * stats::qchisq(p = 0.975, df = 2 * (count + 1)),

      lower_count_99 = 0.5 * stats::qchisq(p = 0.005, df = 2 * count),
      upper_count_99 = 0.5 * stats::qchisq(p = 0.995, df = 2 * (count + 1)),

      # convert to rates per 1000
      lower_95 = (lower_count_95 / patients) * 1000,
      upper_95 = (upper_count_95 / patients) * 1000,
      lower_99 = (lower_count_99 / patients) * 1000,
      upper_99 = (upper_count_99 / patients) * 1000,

      # categorise points based on their position relative to confidence limits
      marker_category = dplyr::case_when(
        !(dplyr::between(
          x = rate_per_1000,
          left = lower_99,
          right = upper_99
        )) ~ "Outside 99%",
        !(dplyr::between(
          x = rate_per_1000,
          left = lower_95,
          right = upper_95
        )) ~ "Outside 95%",
        .default = "Within 95%"
      ) |>
        factor(levels = c("Outside 99%", "Outside 95%", "Within 95%")),
    )

  # combine the metric names and categories
  df_return <-
    df_metric_names |>
    dplyr::left_join(
      y = df_limits,
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    # remove place:metrics with zero patients (avoid infinite results)
    dplyr::filter_out(patients == 0)

  return(df_return)
}


#' Create dashboard-ready national summary data for the latest and previous months
#'
#' @description
#' This function prepares a national-level dataset suitable for use in the "National View" dashboard. It combines several components:
#' - **Monthly averages** for each metric (latest and previous month)
#' - **Month-to-month change** in national values
#' - **Funnel-plot variation indicators**, proportion of places outside the 95% and 99% limits
#' - **Trendline data**, stored as a list-column of ordered values for each metric
#'
#' @param df T
#' @param month_latest
#' @param month_prev
#'
#' @returns Tibble with one row per metric, containing all dashboard-ready summary fields.
#'
#' @export
#' @examples
get_national_dashboard_data <- function(df, month_latest, month_prev) {
  # get a summary of averages each month
  df_averages <- national_monthly_averages(df = df)

  # get dashboard data for current month
  df_dash_month_curr <-
    df_averages |>
    dplyr::filter(month_zoo == month_latest)

  # get dashboard data for previous month
  df_dash_month_prev <-
    df_averages |>
    dplyr::filter(month_zoo == month_prev)

  # get funnel plot data (to work out number of places outside of limits)
  df_funnel <-
    df |>
    dplyr::filter(
      month_zoo == month_latest,
      metric_id != "P1" # exclude P1 as it doesn't make sense to have a funnel plot for this
    ) |>
    dplyr::distinct(metric) |>
    dplyr::pull(metric) |>
    purrr::map_dfr(
      .f = \(.x) {
        get_data_for_funnel_plot(
          df = df,
          month_selected = month_latest,
          metric_selected = .x
        )
      }
    ) |>
    dplyr::summarise(
      n_places = dplyr::n(),
      n_outside = sum(marker_category != "Within 95%"),
      place_outside_limit_rate = n_outside / n_places,
      .by = metric_block
    )

  # get the number of places contributing to each metric
  # df_place_count <- national_monthly_place_count(df = df)

  # get the trendline data
  df_trendline <-
    df_averages |>
    dplyr::select(metric_id, metric_block, value_type, month_zoo, value) |>
    dplyr::summarise(
      trendline = list(value[order(month_zoo)]),
      .by = c(metric_id, metric_block, value_type)
    )

  # combine the data
  df_dashboard <-
    df_dash_month_curr |>
    dplyr::select(metric_block, metric, month_current = value) |>
    # add in previous month's values and work out the difference
    dplyr::left_join(
      y = df_dash_month_prev |>
        dplyr::select(metric_block, month_previous = value),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    dplyr::mutate(
      month_diff = month_current - month_previous
    ) |>
    # add in funnel data
    dplyr::left_join(
      y = df_funnel |>
        dplyr::select(metric_block, place_outside_limit_rate),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    # add in trendline
    dplyr::left_join(
      y = df_trendline |>
        dplyr::select(metric_block, trendline),
      by = dplyr::join_by(x$metric_block == y$metric_block)
    ) |>
    # remove `metric_block` as no longer needed
    dplyr::select(-c(metric_block)) |>
    # put `month_previous` before `month_current`
    dplyr::relocate("month_previous", .before = "month_current")

  return(df_dashboard)
}

#' Display the national dashboard
#'
#' @description
#' Generates an interactive national-level dashboard table using `{reactable}`
#' and `{reactablefmtr}`.
#' The function first prepares the underlying dataset via
#' `get_national_dashboard_data()`, then renders a styled dashboard containing
#' key monthly metrics, differences, data bars and trendlines.
#'
#' @param df A data frame containing the raw input data from which national-level dashboard metrics will be derived
#' @param month_latest A zoo::yearmon() object indicating the most recent reporting month to display
#' @param month_prev A zoo::yearmon() object indicating the comparison month (typically the month preceding `month_latest`)
#'
#' @returns A `reactable` widget representing the national dashboard.
#'
#' @examples
#' \dontrun{
#' display_dashboard_national(
#'   df = my_data,
#'   month_latest = zoo::as.yearmon("Mar 2026"),
#'   month_prev = zoo::as.yearmon("Feb 2026")
#' )
#' }
display_dashboard_national <- function(df, month_latest, month_prev) {
  # get the data
  df_dashboard <- get_national_dashboard_data(
    df = df,
    month_latest = month_latest,
    month_prev = month_prev
  )

  # produce as a reactable table dashboard
  suppressWarnings(
    df_dashboard |>
      reactable::reactable(
        pagination = FALSE,
        searchable = TRUE,
        defaultColDef = reactable::colDef(
          maxWidth = 100
        ),
        columns = list(
          metric = reactable::colDef(
            name = "Metric",
            minWidth = 250,
            maxWidth = 1000
          ),
          month_previous = reactable::colDef(
            name = month_prev |> as.character(),
            format = reactable::colFormat(digits = 1)
          ),
          month_current = reactable::colDef(
            name = month_latest |> as.character() |> glue::glue(" (latest)"),
            format = reactable::colFormat(digits = 1)
          ),
          month_diff = reactable::colDef(
            name = "Difference",
            format = reactable::colFormat(digits = 1),
            cell = arrow_cell,
            html = TRUE,
            style = function(value) {
              list(
                borderRight = "0.5px solid #f5f6fa",
                paddingRight = "8px"
              )
            },
            headerStyle = list(
              borderRight = "0.5px solid #f5f6fa"
            )
          ),
          place_outside_limit_rate = reactable::colDef(
            name = "Outside limit rate",
            cell = reactablefmtr::data_bars(
              data = df_dashboard,
              fill_color = "#eec0e0",
              background = "#f5f6fa",
              text_position = "inside-base",
              number_fmt = scales::percent_format(accuracy = 1),
              max_value = 1,
              min_value = 0
            ),
            align = "left"
          ),
          trendline = reactable::colDef(
            name = "Trend",
            minWidth = 150,
            maxWidth = 1000,
            cell = reactablefmtr::react_sparkline(
              data = df_dashboard,
              show_area = TRUE,
              line_color = "#5881c1",
              highlight_points = reactablefmtr::highlight_points(
                min = "#686f73",
                max = "#686f73"
              )
            )
          )
        ),
        theme = reactable::reactableTheme(
          style = list(
            fontFamily = "Roboto, Arial, sans-serif"
          )
        )
      )
  )
}


#' Display a national data coverage table
#'
#' @description
#' Creates a dashboard-friendly table showing which Places have processed data
#' available for each month. The table is structured with Places as rows and
#' months as columns, with each cell indicating whether data for that
#' Place-month combination is present in the processed dataset.
#'
#' This view is intended to provide a clear overview of **data coverage**
#' across all expected Places, highlighting gaps where processed data is missing.
#'
#' @details
#' The function performs the following steps:
#'
#' **1. Define expected Places**
#' Uses a fixed vector of Places (created in `global.R`) to ensure the table
#' includes all Places from which dadta is expected, even if no processed data
#' is present for a given month.
#'
#' **2. Construct a complete Place x Month grid**
#' All combinations of expected Places and observed months are generated using
#' `tidyr::expand_grid()`.
#'
#' **3. Identify processed submissions**
#' The input dataset is reduced to distict Place-month pairs, which represent
#' processed submissions. These are marked with a check symbol (`"✔️"`).
#'
#' **4. Join and reshape**
#' The processed submissions are left-joined onto the full grid, then pivoted
#' wider so that each month becomes a column. Missing submissions are represented
#' by empty strings.
#'
#' **5. Render a reactable table**
#' The resulting wide-format table is displayed using `{reactable}`, with:
#' - Places as sticky left-hand column
#' - Months as columns
#' - Checkmarks indicating processed data
#' - Search, sorting, highlighting and responsive resizing enabled
#'
#' @param df A tibble of metric information
#'
#' @returns A `reactable` widget displaying a Place x Month data coverage matrix.
#'
#' @examples
#' \dontrun{
#' display_national_data_coverage_table(df)
#' }
display_national_data_coverage_table <- function(df) {
  # get a matrix of submissions from each place
  all_months <- df$month_zoo |> unique() |> sort()

  # get all combinations of place and month
  submission_grid <- tidyr::expand_grid(
    place = expected_places,
    month_zoo = all_months
  )

  # get a summary of received & processed submissions
  submissions_received <- df |>
    dplyr::distinct(place, month_zoo) |>
    dplyr::mutate(received = "✔️")

  # join in received data
  submission_status <- submission_grid |>
    dplyr::left_join(
      y = submissions_received,
      by = c("place", "month_zoo")
    ) |>
    # dplyr::mutate(received = !is.na(received)) |>
    tidyr::pivot_wider(
      names_from = month_zoo,
      values_from = received,
      values_fill = ""
    )

  # add a dq flag
  submission_status <-
    submission_status |>
    dplyr::left_join(
      y = df |> dplyr::distinct(place, dq = flag_high_dq),
      by = c("place")
    ) |>
    dplyr::relocate(dq, .before = place) |>
    dplyr::mutate(
      dq = dplyr::if_else(
        condition = dq,
        true = "⭐",
        false = ""
      )
    )

  # render with reactable
  reactable::reactable(
    data = submission_status,
    pagination = FALSE,
    searchable = TRUE,
    sortable = TRUE,
    highlight = TRUE,
    resizable = TRUE,
    defaultColDef = reactable::colDef(
      minWidth = 45
    ),
    columns = list(
      dq = reactable::colDef(
        sticky = "left",
        name = "DQ",
        maxWidth = 50
      ),
      place = reactable::colDef(sticky = "left", name = "Place", minWidth = 200)
    ),
    theme = reactable::reactableTheme(
      style = list(
        fontFamily = "Roboto, Arial, sans-serif"
      )
    )
  )
}

#' Prepare national-level engagement data
#'
#' @description
#' This function takes a long-format dataset of cohort and engagement metrics
#' and produces a monthly summary suitable for plotting national-level
#' engagement trends. It returns one row per month with:
#' - total cohort size
#' - number of contributing places
#' - total engaged population
#' - number of places with active engagement
#' - engagement rates
#' - formatted hover text for visualisation
#'
#' @param df A tibble or data frame containing metric data.
#'
#' @returns A data frame with one row per month and derived engagement metrics
#'
#' @examples
#' \dontrun{
#' get_data_for_national_engagement(df = df)
#' }
get_data_for_national_engagement <- function(df) {
  # get details for the total number of people in the cohort each month
  part1_cohort <-
    df |>
    dplyr::filter(
      demographic_type == "Total",
      value_type == "patients",
      !is.na(value) # need to do this in case a place left all blank
    ) |>
    # summarise by Place and month
    dplyr::summarise(
      .by = c(place, month_zoo),
      value = median(value, na.rm = TRUE) # taking the median to handle small number of cases where cohort size varies across metrics
    ) |>
    # summarise
    dplyr::summarise(
      .by = month_zoo,
      cohort_size = sum(value, na.rm = TRUE),
      n_places = dplyr::n_distinct(place, na.rm = TRUE)
    )

  # get details for the total number of people engaged each month
  part2_engaged <-
    df |>
    dplyr::filter(
      demographic_type == "Total",
      metric_id == "P1"
    ) |>
    # summarise
    dplyr::summarise(
      .by = month_zoo,
      engaged_pop = sum(value, na.rm = TRUE),
      n_places_engaged = sum(flag_actively_engaged, na.rm = TRUE)
    )

  # combine the two data and prepare for plotting
  df_return <-
    dplyr::left_join(
      x = part1_cohort,
      y = part2_engaged,
      by = dplyr::join_by(x$month_zoo == y$month_zoo)
    ) |>
    dplyr::mutate(
      month_zoo = month_zoo |> zoo::as.yearmon(),
      month_dt = month_zoo |> zoo::as.Date(frac = 0),

      # derived metrics
      engagement_rate = engaged_pop / cohort_size,
      place_engagement_rate = n_places_engaged / n_places,

      # hover text for {plotly}
      hover_text = glue::glue(
        "<b>{month_zoo}</b>
      Target cohort: <b>{prettyunits::pretty_num(cohort_size)}</b>
      Engaged population: <b>{prettyunits::pretty_num(engaged_pop)}</b>
      Engagement rate: <b>{scales::percent(engagement_rate)}</b>
      Places engaging: <b>{n_places_engaged}</b> out of <b>{n_places}</b> (<b>{scales::percent(place_engagement_rate, accuracy = 1)}</b>)
      "
      )
    )

  return(df_return)
}

#' Display national engagement plot with procedural annotations
#'
#' @description
#' This function takes a monthly engagement dataset (as produced by `get_data_for_national_engagement()`) and generates a {plotly} visual showing cohort size, engaged population and a set of automatically detected milestone annotations.
#'
#' @param df A data frame containing:
#' - month_dt (Date)
#' - cohort_size
#' - engaged_pop
#' - engagement_rate
#' - place_engagement_rate
#' - hover_text
#'
#' @returns A {plotly} object
display_national_engagement_plot <- function(df) {
  # define a function to add annotations to a list
  add_annotation_to_list <- function(df, idx = NA, str_desc = "") {
    # if rule is not met then ignore
    if (is.na(idx)) {
      return(ann_list)
    }

    # construct an annotation
    new_x <- df$month_dt[idx]
    new_y <- df$engaged_pop[idx]

    # count how many existing annotations already use this point
    same_point_count <- sum(vapply(
      ann_list,
      function(a) a$x == new_x && a$y == new_y,
      logical(1)
    ))

    # offset each additional annotation by 20px downward
    offset <- same_point_count * 20

    # construct the annotation
    annotation <- list(
      x = df$month_dt[idx],
      y = df$engaged_pop[idx],
      text = str_desc,
      showarrow = TRUE,
      arrowhead = 2,
      xanchor = "right",
      ax = -20,
      ay = -40 - offset # progressively shift down
    )

    return(append(ann_list, list(annotation)))
  }

  # start the annotations list
  ann_list <- list()

  # engagement rate thresholds
  thresholds <- c(
    "Engagement > 10%" = 0.10,
    "Engagement > 20%" = 0.20,
    "Engagement > 50%" = 0.50,
    "Engagement > 80%" = 0.80
  )

  for (label in names(thresholds)) {
    idx <- which(df$engagement_rate > thresholds[[label]])[1]
    ann_list <- add_annotation_to_list(df = df, idx = idx, str_desc = label)
  }

  ## rule: engagement rate slows
  rate_diff <- diff(df$engagement_rate)
  idx <- which(rate_diff < 0)[1] + 1
  ann_list <- add_annotation_to_list(
    df = df,
    idx = idx,
    str_desc = "Engagement rate growth slows"
  )

  ## rule: largest month-on-month increase
  # mom <- diff(df$engaged_pop)
  # idx <- which.max(mom) + 1
  # ann_list <- add_annotation_to_list(
  #   df = df,
  #   idx = idx,
  #   str_desc = "Largest month-on-month increase"
  # )

  ## rule: engagement rate doubles from baseline
  base <- df$engaged_pop[1] / df$cohort_size[1]
  rate <- df$engaged_pop / df$cohort_size
  idx <- which(rate >= 2 * base)[1]
  ann_list <- add_annotation_to_list(
    df = df,
    idx = idx,
    str_desc = "Engagement rate 2x baseline"
  )

  # engaged population thresholds
  pop_thresholds <- c(
    "Engaged population > 100k" = 1e5L,
    "Engaged population > 200k" = 2e5L
  )

  for (label in names(pop_thresholds)) {
    idx <- which(df$engaged_pop > pop_thresholds[[label]])[1]
    ann_list <- add_annotation_to_list(df = df, idx = idx, str_desc = label)
  }

  # place engagement thresholds
  place_thresholds <- c(
    "Engagement > 50% of places" = 0.50,
    "Engagement > 80% of places" = 0.80
  )

  for (label in names(place_thresholds)) {
    idx <- which(df$place_engagement_rate > place_thresholds[[label]])[1]
    ann_list <- add_annotation_to_list(df = df, idx = idx, str_desc = label)
  }

  # define the x-axis range
  buffer <- lubridate::period(num = 2, units = "weeks")
  xaxis_range <- c(
    df$month_dt |> min(na.rm = TRUE) - buffer,
    df$month_dt |> max(na.rm = TRUE) + buffer
  )

  # construct the plot
  plotly::plot_ly(
    data = df,
    x = ~month_dt,
    hoverinfo = "text",
    text = ~hover_text
  ) |>
    plotly::add_trace(
      y = ~cohort_size,
      type = "scatter",
      mode = "lines",
      name = "Cohort",
      line = list(shape = "hv", color = "#5881c1")
    ) |>
    plotly::add_trace(
      y = ~engaged_pop,
      type = "scatter",
      mode = "markers+lines+fill",
      name = "Engaged",
      line = list(shape = "hv", color = "#f9bf07"),
      marker = list(
        color = "#f9bf07",
        size = 12,
        line = list(color = "#fff", width = 2)
      ),
      fillcolor = adjustcolor("#f9bf07", alpha.f = 0.3),
      fill = "tozeroy"
    ) |>
    plotly::layout(
      # ensure x-axis displays one tick per month
      xaxis = list(
        tickformat = "%b %Y",
        dtick = "M1",
        title = "Submission period",
        range = xaxis_range
      ),
      yaxis = list(title = ""),
      # add the annotations to the plot
      annotations = ann_list,
      # general config
      showlegend = FALSE,
      font = list(family = "Roboto, Arial, sans-serif", size = 16)
    ) |>
    plotly::config(displaylogo = FALSE)
}


#' Prepare demographic cohort data for plotting
#'
#' @description
#' This function take raw metric-level data and produces a summarised dataset
#' suitable for demographic split visualisations. It filters to patient counts,
#' aggregates values at the Place level, then aggregates again to produce
#' national-level cohort sizes for each demographic group and month.
#'
#' The returned data frame includes cohort sizes, proportions, suppression
#' indicators and pre-built text fields for {plotly} hover labels and bar
#' labels.
#'
#' @param df A data frame containing raw metric data.
#'
#' @returns A data frame containing one row per demographic group per month,
#' with the following key columns:
#' - `month_zoo` Reporting month
#' - `month_f` A factor version of the month for animation frames
#' - `demographic_type` Demographic category
#' - `demographic_value` Demographic subgroup
#' - `cohort_size` Total number of patients in the cohort
#' - `cohort_prop` Proportion of the cohort represented by the subgroup
#' - `n_places` Number of Places included
#' - `n_suppressed` Number of Places with suppressed values
#' - `n_place_contrib` Number of places contributing non-suppressed values
#' - `hover_text` Formatted HTML text for {plotly} tooltips
#' - `bar_text` Formatted text for bar labels
#'
#' @examples
#' \dontrun {
#' df_summary <- get_data_for_demographic_split(df = df)
#' }
get_data_for_demographic_split <- function(df) {
  df_return <-
    df |>
    dplyr::filter(
      value_type == "patients",
      metric_id != "P1"
    ) |>
    # summarise by Place
    dplyr::summarise(
      .by = c(
        place,
        month_zoo,
        demographic_type,
        demographic_value,
        value_suppressed
      ),
      value = median(value, na.rm = TRUE),
      any_suppressed = any(value_suppressed)
    ) |>
    # summarise for the national cohort
    dplyr::summarise(
      .by = c(month_zoo, demographic_type, demographic_value),
      cohort_size = sum(value, na.rm = TRUE),
      n_places = dplyr::n_distinct(place, na.rm = TRUE),
      n_suppressed = sum(any_suppressed, na.rm = TRUE),
      n_place_contrib = n_places - n_suppressed
    ) |>
    dplyr::arrange(month_zoo) |>
    dplyr::mutate(
      .by = c(demographic_type, month_zoo),
      # get a chart-friendly month
      month_f = month_zoo |> as.character() |> forcats::as_factor(),
      # remove unused factor levels
      demographic_value = forcats::fct_drop(f = demographic_value),
      cohort_prop = cohort_size / sum(cohort_size, na.rm = TRUE),
      # hover text generation
      hover_cohort = prettyunits::pretty_num(cohort_size),
      hover_cohort_prop = scales::percent(cohort_prop, accuracy = 0.1),
      hover_places = dplyr::if_else(
        condition = n_place_contrib > 1,
        true = "Places",
        false = "Place"
      ),
      hover_text = glue::glue(
        "<b>{demographic_value}</b>
      {hover_cohort} ({hover_cohort_prop})
      Cohort comprised of {n_places - n_suppressed} {hover_places}"
      ),
      bar_text = glue::glue("{hover_cohort} ({hover_cohort_prop})")
    )

  return(df_return)
}


#' Display a demographic split bar chart
#'
#' @description
#' This function takes a pre-summarised dataset produced by
#' `get_data_for_demographic_split()` and generates an animated horizontal bar
#' chart showing cohort sizes by demographic group over time.
#'
#' The chart uses {plotly} and includes:
#' - one frame per month (`month_f`)
#' - bars representing cohort size
#' - labels positioned outside the bars
#' - hover text showing cohort size, proportion and contributing places
#'
#' @param df A data frame containing summarised demographic cohort data.
#' @param selected_demographic A character string specifying which
#' demographic type to display (e.g., `"Age Group"`, `"Ethnic Group"`,
#' `"Deprivation Quintile"`). Defaults to `"Age Group"`.
#'
#' @returns A {plotly} bar chart object
#'
#' @examples
#' \dontrun{
#' df_summary <- get_data_for_demographic_split(df)
#' display_demographic_split_chart(df_summary, "Ethnic Group")
#' }
display_demographic_split_chart <- function(
  df,
  selected_demographic = "Age Group"
) {
  # validate the demographic
  selected_demographic <- rlang::arg_match(
    arg = selected_demographic,
    values = df$demographic_type |> unique() |> as.character()
  )

  # filter the data for the selected demographic
  df_plot <-
    df |>
    dplyr::filter(demographic_type == selected_demographic) |>
    dplyr::mutate(
      demographic_value = demographic_value |>
        forcats::fct_drop() |> # remove any unused factor levels
        forcats::fct_rev() |> # put in reverse order for correct order in plot
        forcats::fct_relevel("Not known", after = 0) # put "Not known" last in the plot
    )

  # gather some information first
  max_x <- max(df_plot$cohort_size, na.rm = TRUE)

  # construct the plot
  p <-
    df_plot |>
    plotly::plot_ly(
      y = ~demographic_value,
      x = ~cohort_size,
      frame = ~month_f,
      type = "bar",
      text = ~bar_text,
      textfont = list(color = "black"),
      textposition = "outside",
      hovertext = ~hover_text,
      hoverinfo = "text",
      color = I("#5881c1")
    ) |>
    plotly::animation_slider(currentvalue = list(prefix = "")) |>
    plotly::layout(
      title = list(text = glue::glue("{selected_demographic}")),
      xaxis = list(title = "", range = c(0, max_x * 1.15), automargin = TRUE),
      yaxis = list(title = ""),
      font = list(family = "Roboto, Arial, sans-serif", size = 16),
      margin = list(l = 40, r = 40, t = 100, b = 60)
    ) |>
    plotly::config(displaylogo = FALSE)

  # return the plot
  return(p)
}

# spaghetti plot functions --------------------------------------------------
#' Prepare metric data for dashboard visualisation
#'
#' @description
#' Filters a submission dataset to a single metric and prepares a set of
#' derived variables required by interactive dashboard visualisations.
#'
#' The function standardises date handling, derives Place-level caseload
#' information and creates HTML hover labels suitable for use within
#' `{plotly}` charts.
#'
#' It is intended to act as a common preprocessing step for multiple
#' visualisations, including national and Place-level spaghetti plots.
#'
#' @param df A tibble containing NNHIP metric submission data
#' @param metric_selected Character string identifying the metric to prepare
#'
#' @details
#' The function:
#'
#' - filters the data to records where `demographic_type == "Total"`
#' - filters the data to the selected metric
#' - derives a formatted Place-month caseload from `value_type == "patients"`
#' - replaces missing engagement counts with zero
#' - converts reporting months from `zoo::yearmon` to `Date`
#' - creates formatted hover labels for use in interactive Plotly charts
#'
#' Caseload values are calculated at the Place-month level and are intended
#' for display within chart tooltips rather than analytical use.
#'
#' @returns
#' A tibble containing the filtered metric data together with the following
#' derived variables:
#'
#' - `caseload`: formatted denominator value for the Place-month
#' - `month_dt`: reporting month converted to `Date`
#' - `hover_label`: HTML-formatted text for Plotly hover interactions
#' - `engagement_num`: engagement count with missing values replaced by zero
#'
#' All original variables are retained
prepare_metric_data <- function(df, metric_selected) {
  df_return <-
    df |>
    dplyr::filter(
      demographic_type == "Total",
      metric == metric_selected
    ) |>
    # prepare some fields for plotting
    dplyr::mutate(
      caseload = dplyr::first(value[value_type == "patients"]) |>
        scales::number(big.mark = ","),
      engagement_num = dplyr::coalesce(engagement_num, 0),
      .by = c(place, month_zoo)
    ) |>
    dplyr::mutate(
      month_dt = zoo::as.Date(month_zoo),
      hover_label = glue::glue(
        "<b>{place}</b>
          {month_zoo}
          Rate: {scales::number(x = value, accuracy = 0.1, big.mark = ',')} per 1,000
          Caseload: {engagement_num} of {caseload}
          "
      )
    )

  return(df_return)
}

#' Calculate monthly population-weighted mean rates
#'
#' @description
#' Calculates monthly national population-weighted mean rates from Place-level
#' submitted numerator and denominator data.
#'
#' The function aggregates reported counts and populations across Places before
#' calculating a single national rate per 1,000 patients for each reporting month.
#'
#' This approach ensures that Places contribute proportionally according to
#' their denominator population and avoids the bias that can arise from taking a
#' simple arithmetic mean of Place-level rates.
#'
#' The resulting dataset is suitable for use in dashboard visualisations,
#' benchmark overlays and summary tables.
#'
#' @param df A tibble containing NNHIP metric submission data, as produced by
#' `prepare_metric_data()`
#'
#' @details
#' The function performs the following steps:
#'
#' - Aggregates numerator (`value_type == "count"`) and denominator
#'   (`value_type == "patients"`) values at the Place-month level.
#' - Removes Place-months where the denominator is missing or equal to zero
#' - Aggregates Place-level numerators and denominators to national level
#' - Calculates the national population-weighted rate per 1,000 patients
#' - Generates hover labels suitable for use in interactive Plotly charts
#' - Sorts the resulting data chronologically
#'
#' The population-weighted rate is calculated as:
#' `(sum(numerator) / sum(denominator)) * 1000`
#'
#' where the sums are taken across all included Places for each reporting month.
#'
#' @returns
#' A tibble containing one record per reporting month with the following derived
#' variables
#'
#' - `numerator`: aggregated national numerator
#' - `denominator`: aggregated national denominator
#' - `rate`: population-weighted national rate per 1,000 patients
#' - `hover_label`: HTML-formatted label for Plotly hover interactions
#'
#' The original grouping variables (`month_zoo`, `month_dt`, `metric_block`)
#' are retained.
get_monthly_population_weighted_means <- function(df) {
  df_return <-
    df |>
    dplyr::summarise(
      numerator = sum(value[value_type == "count"]) |> dplyr::coalesce(0),
      denominator = sum(value[value_type == "patients"]) |>
        dplyr::coalesce(0),
      .by = c(place, month_zoo, month_dt, metric_block)
    ) |>
    # remove entries where the denominator is zero
    dplyr::filter(!is.na(denominator), denominator > 0) |>
    # aggregate up per month and metric to get a national view
    dplyr::summarise(
      numerator = sum(numerator),
      denominator = sum(denominator),
      .by = c(month_zoo, month_dt, metric_block)
    ) |>
    # calculate the rate
    dplyr::mutate(
      rate = (numerator / denominator) * 1000,
      hover_label = glue::glue(
        "<b>Population-weighted mean</b>
        {month_zoo}
        Rate: {scales::number(x = rate, accuracy = 0.1)} per 1,000
        {scales::number(x = numerator, big.mark = ',')} / {scales::number(x = denominator, big.mark = ',')}"
      )
    ) |>
    # sort chronologically
    dplyr::arrange(month_dt)

  return(df_return)
}

#' Caclulate monthly median and inter-quartile range statistics
#'
#' @description
#' Calculates monthly median and inter-quartile range (IQR) statistics from
#' Place-level reported rates.
#'
#' The function summarises the distribution of Place values for each reporting
#' month by calculating the median, 25th percentile and 75th percentile.
#'
#' These statistics can be used to provide national context within interactive
#' visualisations, allowing users to understand the typical range of values
#' reported across participating Places without implying a performance target
#' or benchmark.
#'
#' The resulting dataset is suitable for use in benchmark overlays, summary
#' tables and dashboard visualisations.
#'
#' @param df A tibble containing NNHIP metric submission data, as produced by
#' `prepare_metric_data()`
#'
#' @details
#' The function performs the following steps:
#'
#' - filters the dataset to records where `value_type == "rate_per_1000"`
#' - calculates the median Place rate for each reporting month
#' - calculates the 25th percentle (Q25) and 75th percentile (Q75)
#' - generates hover labels suitable for use within interactive Plotly charts
#' - sorts the resulting dataset chronologically
#'
#' Quartiles are calculated using: `quantile(type = 7)` which correspondds to
#' the default quantile definition used by R.
#'
#' The resulting statistics describe variation across Places and should be
#' interpreted as descriptive summaries rather than targets or measures of
#' performance.
#'
#' @returns
#' A tibble containing one record per reporting month with the following
#' derived variables:
#'
#' - `median`: median Place rate per 1,000 patients
#' - `q25`: 25th percentile rate
#' - `q75`: 75th percentile rate
#' - `hover_label`: HTML-formatted label for Plotly hover interactions
#'
#' The original grouping variables (`month_zoo`, `month_dt`, `metric_block`)
#' are retained.
get_monthly_median_and_iqr <- function(df) {
  df_return <-
    df |>
    dplyr::filter(value_type == "rate_per_1000") |>
    dplyr::summarise(
      median = median(x = value, na.rm = TRUE),
      q25 = quantile(x = value, prob = 0.25, na.rm = TRUE, type = 7),
      q75 = quantile(x = value, prob = 0.75, na.rm = TRUE, type = 7),
      .by = c(month_dt, month_zoo, metric_block)
    ) |>
    dplyr::mutate(
      hover_label = glue::glue(
        "<b>Median and inter-quartile range</b>
          {month_zoo}
          Rate: {scales::number(x = median, accuracy = 0.1)} per 1,000,
          IQR: ({scales::number(q25, accuracy = 1)}, {scales::number(q75, accuracy = 1)})"
      )
    ) |>
    # sort chronologically
    dplyr::arrange(month_dt)

  return(df_return)
}

#' Prepare data for the national spaghetti plot
#'
#' @description
#' Prepares and summarises data required by `display_national_spaghetti_plot()`.
#'
#' The function filters the supplied dataset to a single metric, generates
#' Place-level plotting data, calculates a population-weighted national mean,
#' and calculates monthly median and inter-quartile range statistics.
#'
#' Separating data preparation from visualisation supports caching, improves
#' maintainability and allows the calculated summaries to be reused by multiple
#' dashboard components.
#'
#' @param df A tibble containing metric submission data
#' @param selected_metric_block Integer identifying the metric block to prepare.
#'
#' @returns
#' A named list containing:
#' - `df_p`: Place-level rate data for use in the spaghetti plot
#' - `df_national_pop_weighted_mean`: Monthly population-weighted national rates
#' - `df_national_median_iqr`: Monthly median and inter-quartile range statistics
#'
#' @details
#' The returned datasets are intended to support the visualisation of:
#' - individual Place trajectories
#' - national population-weighted averages
#' - national median rates
#' - inter-quartile range benchmark bands
#'
#' The population-weighted rate is calculated as:
#' `(sum(numerator) / sum(denominator)) * 1000`
#'
#' ensuring that Places contribute proportionally according to their denominator
#' population.
#'
#' Quartiles are calculated from Place-level rates using `quantile(type = 7)`
get_data_for_national_spaghetti_plot <- function(
  df,
  # selected_metric_block = 1
  metric_selected
) {
  # data minimisation
  df_m <- prepare_metric_data(df = df, metric_selected = metric_selected)

  # prepare the data for plotting
  df_p <-
    df_m |>
    # get the reported rates
    dplyr::filter(value_type == "rate_per_1000") |>
    # need to arrange chronologically for {plotly} to show lines correctly
    dplyr::arrange(place, month_dt)

  # prepare the national average
  df_national_pop_weighted_mean <- get_monthly_population_weighted_means(
    df = df_m
  )

  # prepare the national median and iqr
  df_national_median_iqr <- get_monthly_median_and_iqr(df = df_m)

  # compile the data for returning
  list_return <- list(
    "df_p" = df_p,
    "df_national_pop_weighted_mean" = df_national_pop_weighted_mean,
    "df_national_median_iqr" = df_national_median_iqr
  )

  return(list_return)
}

#' Display a national spaghetti plot for NNHIP metrics
#'
#' @description
#' Creates an interactive Plotly spaghetti plot showing monthly Place-level
#' rates alongside optional national benchmark overlays. The visual is intended
#' to support exploration of variation, trends and benchmarking across NNHIP
#' participating Places.
#'
#' @section Visual design:
#' - Individual Places are shown as faint gray trajectories to provide context
#'   without dominating the display
#' - The optional population-weighted mean is displayed as a prominent blue line
#'   with markers
#' - The optional median is displayed as a prominent amber line
#' - The inter-quartile range is displayed as a semi-transparent shaded ribbon
#'   spanning the 25th to 75th percentiles.
#'
#' This approach enables viewers to assess:
#' - overall national trends
#' - variation between Places
#' - whether individual Places fall within the typical range of performance
#'   observed nationally
#'
#' @section Hover information:
#' Place-level hover labels include:
#' - Place name
#' - reporting month
#' - rate per 1,000 patients
#' - engagement and caseload values
#'
#' When enabled, national benchmark overlays provide bespoke hover text
#' describing the summary statistic being displayed together with the relevant
#' numerator, denominator, median or quartile values.
#'
#' Hover interactions are disabled for the IQR ribbon to improve usability and
#' prevent the ribbon obscuring hover events associated with the median line.
#'
#' @section Assumptions:
#' The function assumes that:
#' - reported rates are supplied per 1,000 patients
#' - Each Place contributes at most one value for each metric, month and value
#'   type combination
#' - Numerators are stored using `value_type == "count"`
#' - Denominators are stored using `value_type == "patients"`
#' - Reporting months are stored as `zoo::yearmon` objects
#'
#' @param df A tibble containing metric submission data. The dataset is
#' expected to contain the following variables:
#' - `place`
#' - `month_zoo`
#' - `metric_block`
#' - `metric_details`
#' - `value`
#' - `value_type`
#' - `engagement_num`
#' - `demographic_type`
#'
#' @param selected_metric_block Integer identifying the metric block to be
#' displayed. Defaults to `1`.
#' @param show_mean Logical indicating whether a national population-weighted
#' mean should be displayed. Defaults to `FALSE`
#' @param show_median_iqr Logical indicating whether the national median and
#' inter-quartile range (IQR) should be displayed. Defaults to `FALSE`.
#'
#' @details
#' The base visual consists of a spaghetti plot showing the monthly rate per
#' 1,000 patients for each Place.
#'
#' Place trajectories are displayed as low-opacity grey lines to emphasise
#' overall trends and variation whilst avoiding visual clutter.
#'
#' When `show_mean = TRUE`, a national population-weighted mean rate is
#' overlaid. This is calculated by aggregating reported numerators and
#' denominators across Places and calculating:
#' `(sum(numerator) / sum(denominator)) * 1000`.
#'
#' This approach ensures that larger Place populations contribute
#' proportionately to the national estimate.
#'
#' When `show_median_iqr = TRUE`, the median Place rate is displayed as a
#' highlighted line together with an inter-quartile range ribbon spanning the
#' 25th and 75th percentiles.
#'
#' The chart includes interactive hover labels providing contextual information
#' for each Place-month observation, including Place name, reporting period,
#' reported rate and caseload.
#'
#' Dates are converted from `zoo::yearmon` format to `Date` objects to support
#' Plotly date-axis formatting and ensure correct chronological line rendering.
#'
#' @returns
#' A Plotly htmlwidget object suitable for rendering within a Shiny application,
#' Quarto document or R Markdown report.
#'
#' The returned object contains:
#' - One line trace per Place
#' - An optional population-weighted mean trace
#' - An optional median trace
#' - An optional inter-quartile range ribbon
#' - Interactive hover functionality
display_national_spaghetti_plot <- function(
  data_list = NULL,
  show_mean = FALSE,
  show_median_iqr = FALSE
) {
  # get a title for the chart (ensure it fits in the plot area)
  str_title <- data_list$df_p |>
    dplyr::pull(metric_details) |>
    dplyr::first(default = "Metric") |>
    stringr::str_wrap(width = 100) |>
    stringr::str_replace_all(pattern = "\n", replacement = "<br>")

  # plotting
  p <- plotly::plot_ly() |>
    plotly::add_trace(
      data = data_list$df_p,
      x = ~month_dt,
      y = ~value,
      split = ~place,
      name = "Place",
      type = "scatter",
      mode = "lines",
      text = ~hover_label,
      hoverinfo = "text",
      line = list(color = "rgba(53, 59, 72, 0.1)")
    )

  # add mean if requested ----
  if (show_mean == TRUE) {
    # add elements to the plot
    p <- p |>
      plotly::add_trace(
        data = data_list$df_national_pop_weighted_mean,
        x = ~month_dt,
        y = ~rate,
        name = "Population-weighted mean",
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "rgba(39, 60, 117, 0.9)", width = 4),
        marker = list(size = 10, color = "rgba(25, 42, 86, 1.0)"),
        text = ~hover_label,
        hoverinfo = "text"
      )
  }

  # add median and iqr if requested ----
  if (show_median_iqr == TRUE) {
    # add elements to the plot
    p <- p |>
      # add the iqr ribbon
      plotly::add_ribbons(
        data = data_list$df_national_median_iqr,
        x = ~month_dt,
        ymin = ~q25,
        ymax = ~q75,
        name = "Median",
        line = list(width = 0),
        fillcolor = "rgba(251, 197, 49, 0.2)",
        hoverinfo = "skip"
      ) |>
      # add the median
      plotly::add_trace(
        data = data_list$df_national_median_iqr,
        x = ~month_dt,
        y = ~median,
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "rgba(251, 197, 49, 0.9)", width = 4),
        marker = list(size = 10, color = "rgba(225, 177, 44, 1.0)"),
        text = ~hover_label,
        hoverinfo = "text"
      )
  }

  # add some formatting
  p <- p |>
    plotly::layout(
      xaxis = list(
        title = "Reporting month",
        tickformat = "%b %Y",
        dtick = "M1"
      ),
      yaxis = list(
        title = "Rate per 1,000",
        zeroline = FALSE
      ),
      title = list(text = str_title),
      font = list(family = "Roboto, Arial, sans-serif", size = 16),
      showlegend = FALSE,
      margin = list(l = 40, r = 40, t = 100, b = 60)
    ) |>
    plotly::config(displaylogo = FALSE)

  # return the plot
  return(p)
}

#' Calculate similarity between two Place metric trajectories
#'
#' @description
#' Calculates a set of similarity measures between two numeric time-series
#' vectors representing Place trajectories.
#'
#' The function is designed to support identification of nearest neighbours
#' based on similarity of trends over time. It returns:
#'
#' - Pearson correlation
#' - Euclidean distance
#' - Number of overlapping observations
#'
#' Similarity is only calculated when the two series contain a minimum number
#' of overlapping non-missing observations.
#'
#' @param x Numeric vector representing the first trajectory
#' @param y Numeric vector representing the second trajectory
#' @param min_overlap Integer indicating the minimum number of overlapping
#' non-missing observations required before similarity statistics
#' are calculated. Defaults to `4`.
#'
#' @details
#' The function first counts the number of overlapping observations between `x`
#' and `y`: `sum(!is.na(x) & !is.na(y))`
#'
#' If the number of overlapping observations is less than `min_overlap`, the
#' function returns:
#'
#' - `correlation = NA`,
#' - the observed overlap count
#'
#' This prevents similarity estimates from being calculated using an insufficient
#' number of shared time periods.
#'
#' When sufficient overlap exists:
#'
#' - Pearson correlation is calculated using `use = "pairwise.complete.obs"`
#' - Euclidean distance is calculated using all available overlapping observations
#'
#' Correlation measures similarity in the shape and direction of the trajectories,
#' whilst Euclidean distance measures their absolute separation.
#'
#' These measures answer different analytical questions:
#'
#' - High correlation indicates Places follow a similar pattern over time
#' - Low distance indicates Places have similar values over time
#'
#' @returns
#' A tibble containing a single row with:
#'
#' - `correlation`: Pearson correlation coefficient
#' - `distance`: Euclidean distance between the two trajectories
#' - `overlap`: Number of overlapping observations
#'
#' If the number of overlapping observations is below `min_overlap`,
#' `correlation` and `distance` are returned as `NA` whilst `overlap` contains
#' the observed overlap count.
calculate_similarity <- function(x, y, min_overlap = 4) {
  # input validation
  stopifnot(
    is.numeric(x),
    is.numeric(y),
    length(x) == length(y)
  )

  # work out the number of months overlap
  idx <- !is.na(x) & !is.na(y)
  overlap <- sum(idx)

  # return a standard tibble if there are too few overlapping observations
  if (overlap < min_overlap) {
    return(
      tibble::tibble(
        correlation = NA_real_,
        distance = NA_real_,
        overlap = overlap
      )
    )
  }

  # work out the Euclidean distance
  distance <- sqrt(sum((x[idx] - y[idx])^2, na.rm = TRUE))

  # return tibble
  df_return <- tibble::tibble(
    correlation = cor(x = x, y = y, use = "pairwise.complete.obs"),
    distance = distance,
    overlap = overlap
  )
  return(df_return)
}

#' Identify nearest neighbour Places based on trajectory similarity
#'
#' @description
#' Idenfifies Places whose metric trajectories are most similar to a selected
#' Place.
#'
#' The function compares indexed Place-level rate trajectories and ranks other
#' Places according to either Pearson correlation or Euclidean distance.
#'
#' Prior to comparison, each Place's trajectory is indexed to its first reported
#' non-missing value, allowing similarity to be assessed on the basis of
#' relative change over time rather than absolute rate values.
#'
#' The function is intended to support Place-level benchmarking and exploratory
#' analysis by identifying Places exhibiting similar patterns of change.
#'
#' @param df A tibble containing Place-level rate data.
#' @param place_selected Character string identifying the Place for which
#' neighbours should be identified.
#' @param n Integer indicating the number of neighbours to return. Defaults to `5`.
#' @param method Character indicating the similarity metric to use. Must be one of:
#' - `"correlation"`
#' - `"euclidean"`
#' Defaults to `"correlation"`
#' @param min_overlap Integer indicating the minimum number of overlapping
#' non-missing monthly observations required before two Places can be compared.
#' Defaults to `4`.
#'
#' @details
#' The function performs the following steps:
#'
#' - Indexes each Place's trajectory such that the first observed value equals 100.
#' - Creates a complete Place-month grid to make missing observations explicit.
#' - Reshapes the data into a Place-by-month matrix
#' - Calculates pairwise similarity between the selected Place and all other Places.
#' - Filters comparisons that do not meet the minimum overlap requirement.
#' - Ranks candidate neighbours according to the selected similarity measure.
#'
#' When `method == "correlation"`, Places are ranked by descending Pearson
#' correlation coefficient. Higher values indicate more similar trajectories.
#'
#' When `method == "euclidean"`, Places are rankd by ascending Euclidean distance.
#' Smaller values indicate more similar trajectories.
#'
#' Similarity statistics are calculated using `calculate_similarity()`.
#'
#' @returns
#' A tibble containing up to `n` nearest neighbour Places with the following variables:
#' - `place`: neighbouring Place
#' - `similarity_method`: method used for ranking
#' - `correlation`: Pearson correlation coefficient
#' - `distance`: Euclidean distance
#' - `overlap`: number of overlapping monthly observations
#'
#' Results are ordered from most similar to least similar according to the selected method.
get_nearest_neighbours_by_trajectory <- function(
  df,
  place_selected,
  n = 5,
  method = c("correlation", "euclidean"),
  min_overlap = 4
) {
  # input validation
  method <- match.arg(arg = method, choices = c("correlation", "euclidean"))
  stopifnot(
    is.numeric(n),
    length(n) == 1
  )

  # index each place's rate on their first month's return
  df_indexed <-
    df |>
    dplyr::select(place, month_dt, value) |>
    dplyr::arrange(place, month_dt) |>
    dplyr::mutate(
      # baseline_rate = dplyr::first(value[!is.na(value)]),
      baseline_rate = if (all(is.na(value))) {
        NA_real_
      } else {
        dplyr::first(value[!is.na(value)])
      },
      value_index = (value / baseline_rate) * 100,
      .by = place
    ) |>
    tidyr::complete(place, month_dt)

  # pivot wider and convert to a matrix
  mat <-
    df_indexed |>
    dplyr::select(place, month_dt, value_index) |>
    tidyr::pivot_wider(names_from = month_dt, values_from = value_index) |>
    tibble::column_to_rownames("place") |>
    as.matrix()

  if (!place_selected %in% rownames(mat)) {
    stop("Selected place not found")
  }

  # work out the nearest neighbour statistics for all other Places
  df_neighbours_stats <-
    purrr::map_dfr(
      .x = setdiff(rownames(mat), place_selected),
      .f = function(p) {
        # work out similarity with selected place
        result <- calculate_similarity(
          x = mat[place_selected, ],
          y = mat[p, ],
          min_overlap = min_overlap
        )

        # return as a tibble
        dplyr::bind_cols(
          tibble::tibble(place = p, similarity_method = method),
          result
        )
      }
    )

  # select matching records
  df_neighbours <-
    if (method == "correlation") {
      df_neighbours_stats |>
        dplyr::filter(!is.na(correlation)) |>
        dplyr::arrange(dplyr::desc(correlation)) |>
        dplyr::slice_head(n = n)
    } else {
      df_neighbours_stats |>
        dplyr::filter(!is.na(distance)) |>
        dplyr::arrange(distance) |>
        dplyr::slice_head(n = n)
    }

  # return
  return(df_neighbours)
}

#' Prepare data for Place-level spaghetti plot
#'
#' @description
#' Prepares and summarises all datasets required to support the Place-level
#' spaghetti plot visualisation.
#'
#' The function filters the supplied dataset to a selected metric, derives
#' Place-level plotting datasets, identifies the selected Place's engagement
#' start month, calculates national benchmark statistics and identifies
#' trajectory-based nearest neighbours using both correlation and Euclidean
#' distance methods.
#'
#' The returned objects are inteded for use by `display_place_spaghetti_plot()`
#' and related Place-based dashboard components.
#'
#' @param df A tibble containing NNHIP metric submission data.
#' @param df_comparators A tibble containing comparator metric data.
#' @param metric_selected Character string identifying the metric to be displayed.
#' @param place_selected Character string identifying the Place to be displayed.
#'
#' @details
#' The function performs the following steps:
#'
#' - Validates user inputs
#' - Filters and prepares data for the selected metric using `prepare_metric_data()`
#' - Creates a Place-level rate dataset for all Places.
#' - Isolates the selected Place's trajectory.
#' - Identifies whether the selected Place has submitted data for the selected metric
#' - Identifies whether the selected Place has reported active cohort engagement
#' - Determines the first month of reported cohort engagement
#' - Calculates population-weighted mean rates using
#'   `get_monthly_population_weighted_means()`.
#' - Calculates national median and inter-quartile range statistics using
#'   `get_monthly_median_and_iqr()`
#' - Identifies nearest neighbour Places based on trajectory similarity using
#'   - Pearson correlation
#'   - Euclidean correlation
#' - Augments nearest neighbour datasets with similarity statistics and
#'   hover-label information suitable for use within interactive Plotly charts.
#'
#' Nearest neighbours are identified from indexed Place trajectories, allowing
#' Places with similar trends to be identified even when their absolute rates
#' differ substantially.
#'
#' If the selected Place has not submitted data for the chosen metric, empty
#' nearest-neighbour datasets are returned and engagement statistics are not
#' calculated.
#'
#' @returns
#' A named list containing:
#' - `selected_place`: Name of the selected place
#' - `df_all_places`: Place-level rate data for all Places, suitable for
#'   background spaghetti traces
#' - `df_selected_place`: Place-level rate data for the selected Place.
#' - `nearest_neighbours_correlation`: Summary table of nearest neighbours
#'   identified using Pearson correlation
#' - `nearest_neighbours_distance`: Summary table of nearest neighbours
#'   identified using Euclidean distance
#' - `df_nearest_neighbours_correlation`: Plot-ready dataset for correlation-
#'   based neighbours, including similarity statistics and hover labels
#' - `df_nearest_neighbours_distance`: Plot-ready dataset for distance-based
#'   neighbours, including similarity statistics and hover labels
#' - `flag_selected_place_has_data`: Logical flag indicating whether the
#'   selected Place has data for the chosen metric
#' - `flag_selected_place_is_engaging`: Logical flag indicating whether the
#'   selected Place has reported active cohort engagement.
#' - `month_dt_place_engagement`: Date corresponding to the first month in
#'   which the selected Place reported active cohort engagement. Returns `NULL`
#'   if no engagement is reported.
#' - `df_national_pop_weighted_mean`: Monthly national population-weighted mean rates.
#' - `df_national_median_iqr`: Monthly national median and inter-quartile range statistics.
get_data_for_place_spaghetti_plot <- function(
  df,
  df_comparators,
  metric_selected,
  place_selected
) {
  # input validation
  stopifnot(
    is.data.frame(df),
    length(metric_selected) == 1,
    is.character(metric_selected),
    length(place_selected) == 1,
    is.character(place_selected)
  )

  # data minimisation
  df_m <- prepare_metric_data(df = df, metric_selected = metric_selected)

  # prepare the data for plotting
  df_all_places <-
    df_m |>
    # get the reported rates
    dplyr::filter(value_type == "rate_per_1000") |>
    # need to arrange chronologically for {plotly} to show lines correctly
    dplyr::arrange(place, month_dt)

  # get the selected place
  df_selected_place <-
    df_all_places |>
    dplyr::filter(place == place_selected)

  # flag when the selected place has no data
  flag_selected_place_has_data <- nrow(df_selected_place) > 0

  # flag if the place is engaging with their cohort
  flag_selected_place_is_engaging <- flag_selected_place_has_data &&
    any(df_selected_place$flag_actively_engaged == 1, na.rm = TRUE)

  # identify the month when the selected place first reported engagement
  month_dt_place_engagement <-
    if (flag_selected_place_is_engaging) {
      df_selected_place |>
        dplyr::filter(flag_actively_engaged == 1) |>
        dplyr::slice_min(order_by = month_dt, n = 1, with_ties = FALSE) |>
        dplyr::pull(month_dt)
    } else {
      NULL
    }

  # prepare the dataset of comparator data (if available)
  df_comparator <-
    df_comparators |>
    dplyr::filter(
      metric == metric_selected,
      place == place_selected,
      month_dt <= max(df_m$month_dt)
    ) |>
    dplyr::arrange(month_dt) |>
    dplyr::mutate(
      comparator_value = value,
      hover_label = glue::glue(
        "<b>Matched population</b>
          {month_zoo}
          Rate: {scales::number(x = value, accuracy = 0.1)} per 1,000
          "
      )
    )

  # prepare the dataset of nearest neighbours (based on correlation)
  if (flag_selected_place_has_data) {
    nearest_neighbours_correlation <- get_nearest_neighbours_by_trajectory(
      df = df_all_places,
      place_selected = place_selected,
      n = 5,
      method = "correlation",
      min_overlap = 4
    )
    df_nearest_neighbours_correlation <-
      df_all_places |>
      dplyr::filter(place %in% nearest_neighbours_correlation$place) |>
      # add in details about the matching
      dplyr::left_join(
        y = nearest_neighbours_correlation |>
          dplyr::select(place, correlation, distance, overlap),
        by = "place"
      ) |>
      # update the hover label
      dplyr::mutate(
        correlation_label = correlation |> scales::number(accuracy = 0.01),
        distance_label = distance |> scales::number(accuracy = 1),
        hover_label = glue::glue(
          "{hover_label}
        
        Distance: {distance_label} (lower indicates a more similar trajectory)
        Correlation: {correlation_label} (higher indicates a more similar trajectory)
        Overlapping months: {overlap}
        "
        )
      )

    # prepare the dataset of nearest neighbours (based on distance)
    nearest_neighbours_distance <- get_nearest_neighbours_by_trajectory(
      df = df_all_places,
      place_selected = place_selected,
      n = 5,
      method = "euclidean",
      min_overlap = 4
    )
    df_nearest_neighbours_distance <-
      df_all_places |>
      dplyr::filter(place %in% nearest_neighbours_distance$place) |>
      # add in details about the matching
      dplyr::left_join(
        y = nearest_neighbours_distance |>
          dplyr::select(place, correlation, distance, overlap),
        by = "place"
      ) |>
      # update the hover label
      dplyr::mutate(
        correlation_label = correlation |> scales::number(accuracy = 0.01),
        distance_label = distance |> scales::number(accuracy = 1),
        hover_label = glue::glue(
          "{hover_label}
        
        Distance: {distance_label} (lower indicates a more similar trajectory)
        Correlation: {correlation_label} (higher indicates a more similar trajectory)
        Overlapping months: {overlap}
        "
        )
      )
  } else {
    df_nearest_neighbours_correlation <- tibble::tibble()
    df_nearest_neighbours_distance <- tibble::tibble()
    nearest_neighbours_distance <- tibble::tibble()
    nearest_neighbours_correlation <- tibble::tibble()
  }

  # prepare the national average
  df_national_pop_weighted_mean <- get_monthly_population_weighted_means(
    df = df_m
  )

  # prepare the national median and iqr
  df_national_median_iqr <- get_monthly_median_and_iqr(df = df_m)

  # compile the data for returning
  list_return <- list(
    "selected_place" = place_selected,
    "df_all_places" = df_all_places,
    "df_selected_place" = df_selected_place,
    "df_comparator" = df_comparator,
    "nearest_neighbours_correlation" = nearest_neighbours_correlation,
    "nearest_neighbours_distance" = nearest_neighbours_distance,
    "df_nearest_neighbours_correlation" = df_nearest_neighbours_correlation,
    "df_nearest_neighbours_distance" = df_nearest_neighbours_distance,
    "flag_selected_place_has_data" = flag_selected_place_has_data,
    "flag_selected_place_is_engaging" = flag_selected_place_is_engaging,
    "month_dt_place_engagement" = month_dt_place_engagement,
    "df_national_pop_weighted_mean" = df_national_pop_weighted_mean,
    "df_national_median_iqr" = df_national_median_iqr
  )
  return(list_return)
}


#' Display a Place-level spaghetti plot for NNHIP metrics
#'
#' @description
#' Creates an interactive Plotly visualisation showing the trajectory of a
#' selected Pplace over time for a chosen metric.
#'
#' The chart can optionally display:
#'
#' - all participating Places as low-opacity background trajectories
#' - nearest-neighbour Places identified using trajectory similarity
#' - a population-weighted national mean
#' - a national median and inter-quartile range (IQR)
#' - a marker indicating the first month in which the selected Place reported
#' active cohort engagement
#'
#' The selected Place is always displayed as the primary visual focus.
#'
#' @param data_list A named list produced by `get_data_for_place_spaghetti_plot()`
#' @param show_places Logical indicating whether all participating Places
#' should be displayed as faint beackground trajectories. Defaults to `FALSE`.
#' @param show_neighbours_correlation Logical indicating whether trajectory
#' neighbours identified using Pearson correlation should be displayed.
#' Defaults to `FALSE`.
#' @param show_neighbours_distance Logical indicating whether trajectory
#' neighbours identified using Euclidean distance should be displayed. Defaults to `FALSE`.
#' @param show_engagement_month Logical indicating whether the first reported
#' cohort engagement period should be highlighted. Defaults to `FALSE`.
#' @param show_mean Logical indicating whether a national population-weighted
#' mean should be displayed. Defaults to `FALSE`.
#' @param show_median_iqr Logical indicating whether the national median and
#' inter-quartile range should be displayed. Defaults to `FALSE`
#'
#' @details
#' The function produces a Place-focused spaghetti plot in which:
#'
#' - the selected Place is displayed in a prominent blue trajectory
#' - optional background Place traces to provide national context
#' - optional nearest-neighbour traces provide comparison with Places
#'   exhibiting similar patterns of change
#' - optional national benchmark overlays provide additional context for
#'   interpreting trends and variation
#'
#' Nearest neighbour traces are generated using
#' `get_nearest_neighbours_by_trajectory()` and are intended to support
#' exploratory analysis and hypothesis generation.
#'
#' When enabled, the cohort-engagement marker is displayed as:
#'
#' - a shaded region extending from the first month the reported cohort
#' engagement to the latest available month
#' - an annotation identifying the start of the engagement period
#'
#' This helps distinguish baseline activity from activity occurring after
#' the Place began reporting cohort engagement.
#'
#' If the selected Place has not reported a chosen metric, the function
#' returns a placeholder Plotly chart informing the user that data is
#' unavailable.
#'
#' @section Visual design:
#' The chart uses the following visual heirarchy:
#'
#' - Selected Place: prominent blue line and markers
#' - Nearest neighbours: medium-opacity grey lines
#' - All Places: low-opacity grey lines
#' - National population-weighted mean: dark blue line and markers
#' - National median: amber line and markers
#' - Inter-quartile range: semi-transparent amber ribbon
#'
#' This ensures the selected Place remains the primary focus whilst
#' preserving useful contextual information.
#'
#' @section Hover information:
#' The selected Place, national benchmark trances and neighbour traces
#' include custom hover text describing the underlying observations.
#'
#' Nearest-neighbour labels additional display:
#'
#' - trajectory correlation
#' - trajectory distance
#' - overlapping reporting months
#'
#' Hover interactions are intentionally disabled for the IQR ribbon
#' to avoid obscuring the median trace.
#'
#' @returns
#' A Plotly htmlwidget object suitable for rendering within:
#'
#' - Shiny applications
#' - Quarto documents
#' - R Markdown documents
#'
#' Depending on the selection options, the resulting plot may contain:
#'
#' - a selected Place trajectory
#' - Place-elvel background trajectories
#' - nearest-neighbour trajectories
#' - a population-weighted national mean
#' - a median trajectory
#' - an interquartile range ribbon
#' - cohort-engagement annotations
#'
#' If no Place-level data exists for the selected metric, a placeholder chart is returned instead.
display_place_spaghetti_plot <- function(
  data_list = NULL,
  show_comparator = FALSE,
  show_places = FALSE,
  show_neighbours_correlation = FALSE,
  show_neighbours_distance = FALSE,
  show_engagement_month = FALSE,
  show_mean = FALSE,
  show_median_iqr = FALSE
) {
  # get a title for the chart (ensure if fits in the plot area)
  str_title <- data_list$df_all_places |>
    dplyr::pull(metric) |>
    as.character() |>
    dplyr::first(default = "Metric") |>
    stringr::str_wrap(width = 100) |>
    stringr::str_replace_all(pattern = "\n", replacement = "<br>")

  # check there is data for this metric and place
  if (!data_list$flag_selected_place_has_data) {
    return(
      plotly::plot_ly() |>
        plotly::layout(
          title = list(
            text = glue::glue(
              "{str_title}
              <sup>{data_list$selected_place} has not submitted data for this metric</sup>"
            )
          ),
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(list(
            text = "No data available",
            x = 0.5,
            y = 0.5,
            xref = "paper",
            yref = "paper",
            showarrow = FALSE
          ))
        )
    )
  }

  # plotting
  plot_shapes <- list()
  plot_annotations <- list()
  p <- plotly::plot_ly()

  # add in other places if requested ----
  if (show_places == TRUE) {
    # add elements to the plot
    p <- p |>
      plotly::add_trace(
        data = data_list$df_all_places,
        x = ~month_dt,
        y = ~value,
        split = ~place,
        name = "Place",
        type = "scatter",
        mode = "lines",
        text = ~hover_label,
        hoverinfo = "text",
        line = list(color = "rgba(53, 59, 72, 0.1)")
      )
  }

  # add in nearest neighbours (based on correlation) if requested -----
  if (show_neighbours_correlation == TRUE) {
    # add elements to the plot
    p <- p |>
      plotly::add_trace(
        data = data_list$df_nearest_neighbours_correlation,
        x = ~month_dt,
        y = ~value,
        split = ~place,
        name = "Neighbour",
        type = "scatter",
        mode = "lines",
        text = ~hover_label,
        hoverinfo = "text",
        line = list(color = "rgba(53, 59, 72, 0.3)", width = 4)
      )
  }

  # add in nearest neighbours (based on distance) if requested -----
  if (show_neighbours_distance == TRUE) {
    # add elements to the plot
    p <- p |>
      plotly::add_trace(
        data = data_list$df_nearest_neighbours_distance,
        x = ~month_dt,
        y = ~value,
        split = ~place,
        name = "Neighbour",
        type = "scatter",
        mode = "lines",
        text = ~hover_label,
        hoverinfo = "text",
        line = list(color = "rgba(53, 59, 72, 0.3)", width = 4)
      )
  }

  # add in the engagement month reference line if requested ----
  if (
    show_engagement_month == TRUE &&
      data_list$flag_selected_place_is_engaging == TRUE
  ) {
    # define the plot area definition
    plot_shapes <- list(
      list(
        type = "rect",
        x0 = data_list$month_dt_place_engagement,
        x1 = max(data_list$df_selected_place$month_dt),
        y0 = 0,
        y1 = 1,
        xref = "x",
        yref = "paper",
        fillcolor = "rgba(39, 60, 117, 0.05)",
        line = list(width = 0)
      )
    )

    # define the annotation
    plot_annotations <- list(
      list(
        x = data_list$month_dt_place_engagement,
        y = 1.02,
        yref = "paper",
        text = "First reported cohort engagement",
        showarrow = FALSE,
        xanchor = "left",
        yanchor = "bottom"
      )
    )
  }

  # add in the national pop-weighted mean if requested ----
  if (show_mean == TRUE) {
    p <- p |>
      plotly::add_trace(
        data = data_list$df_national_pop_weighted_mean,
        x = ~month_dt,
        y = ~rate,
        name = "Population-weighted mean",
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "rgba(39, 60, 117, 0.9)", width = 4),
        marker = list(size = 10, color = "rgba(25, 42, 86, 1.0)"),
        text = ~hover_label,
        hoverinfo = "text"
      )
  }

  # add median and iqr if requested ----
  if (show_median_iqr == TRUE) {
    # add elements to the plot
    p <- p |>
      # add the iqr ribbon
      plotly::add_ribbons(
        data = data_list$df_national_median_iqr,
        x = ~month_dt,
        ymin = ~q25,
        ymax = ~q75,
        name = "IQR",
        line = list(width = 0),
        fillcolor = "rgba(251, 197, 49, 0.2)",
        hoverinfo = "skip"
      ) |>
      # add the median
      plotly::add_trace(
        data = data_list$df_national_median_iqr,
        x = ~month_dt,
        y = ~median,
        name = "Median",
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "rgba(251, 197, 49, 0.9)", width = 4),
        marker = list(size = 10, color = "rgba(225, 177, 44, 1.0)"),
        text = ~hover_label,
        hoverinfo = "text"
      )
  }

  # add in the comparator trace if requested ----
  if (show_comparator == TRUE) {
    p <- p |>
      plotly::add_trace(
        data = data_list$df_comparator,
        x = ~month_dt,
        y = ~comparator_value,
        name = "Matched population",
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "rgba(72, 126, 176, 0.8))", width = 5),
        marker = list(size = 11, color = "rgba(64, 115, 158, 1)"),
        text = ~hover_label,
        hoverinfo = "text"
      )
  }

  # add in the selected place (should be last to be on top of other traces) ----
  p <- p |>
    plotly::add_trace(
      data = data_list$df_selected_place,
      x = ~month_dt,
      y = ~value,
      name = "Selected place",
      type = "scatter",
      mode = "lines+markers",
      line = list(color = "rgba(0, 168, 255, 0.9)", width = 6),
      marker = list(size = 12, color = "rgba(0, 151, 230, 1.0)"),
      text = ~hover_label,
      hoverinfo = "text"
    )

  # add some formatting
  p <- p |>
    plotly::layout(
      xaxis = list(
        title = "Reporting month",
        tickformat = "%b %Y",
        dtick = "M1"
      ),
      yaxis = list(
        title = "Rate per 1,000",
        zeroline = TRUE,
        rangemode = "tozero"
      ),

      shapes = plot_shapes, # adds the reference line, if requested
      annotations = plot_annotations, # adds the description, if requested

      title = list(text = str_title),
      font = list(family = "Roboto, Arial, sans-serif", size = 16),
      showlegend = FALSE,
      margin = list(l = 40, r = 40, t = 100, b = 60)
    ) |>
    plotly::config(displaylogo = FALSE)

  # return the plot
  return(p)
}

#' National results interpretaton warning
#'
#' @description
#' Creates a dismissable Bootstrap warning alert highlighting the limitations of interpreting natonal NNHIP results.
#'
#' @returns A Shiny HTML tag
national_warning <- function() {
  shiny::div(
    class = paste(
      "alert alert-warning alert-dismissible fade show",
      "d-flex align-items-start gap-2"
    ),
    role = "alert",

    bsicons::bs_icon("exclamation-triangle-fill"),

    shiny::div(
      shiny::tags$strong("Interpretation warning"),
      shiny::p(
        class = "mb-0",
        "National results are descriptive and should not be used to assess programme effectiveness or individual Place performance. See 'Caveat' for further information."
      )
    ),

    shiny::tags$button(
      type = "button",
      class = "btn-close",
      `data-bs-dismiss` = "alert",
      `aria-label` = "Close"
    )
  )
}

#' National results interpretation guidance
#'
#' @description
#' Creates a button-triggered popover explaining the limitations of national NNHIP aggregates and directing users to further guidance.
#'
#' @returns A bslib popover UI component
national_caveat_popover <- function() {
  bslib::popover(
    # Trigger button
    shiny::tags$button(
      type = "button",
      # class = "btn btn-outline-warning btn-sm",
      class = "btn btn-warning btn-sm",

      bsicons::bs_icon("exclamation-triangle-fill"),
      "Interpretation guidance"
    ),

    # Popover content
    title = "Interpreting national results",

    shiny::markdown(
      "NNHIP Places differ considerably in their eligible populations, interventions, implementation dates and reporting practices.
      
      These differences limit the comparability of submitted data and the interpretation of national aggregates.

      Results are descriptive and **should not be used** to assess programme effectiveness or individual Place performance.

      See the **Caveat** tab for further guidance.

      "
    ),

    placement = "bottom"
  )
}
