# reading data ----------------------------------------------------------------
read_index_data <- function() {
  df <- readr::read_csv(
    file = here::here(".secret", "data", "index", "nnhip_index_data.csv"),
    show_col_types = FALSE
  )

  return(df)
}

read_gp_data <- function() {
  # gp practice data from:
  # https://digital.nhs.uk/services/organisation-data-service/data-search-and-export/csv-downloads/gp-and-gp-practice-related-data
  gp <- readr::read_csv(
    file = here::here(".secret", "data", "index", "epraccur.csv"),
    show_col_types = FALSE,
    col_names = c(
      "gp_id",
      "gp_name",
      "nhser_code",
      "icb_code",
      "address_1",
      "address_2",
      "address_3",
      "gp_town",
      "county",
      "postcode",
      "legal_start_date",
      "legal_end_date",
      "status_name",
      "primary_role",
      "target_org_code_commissioner",
      "legal_start_date_commissioner",
      "legal_end_date_commissioner",
      "tel",
      "col19",
      "col20",
      "col21",
      "amended_record_indicator",
      "col23",
      "target_org_code",
      "col25",
      "role_id",
      "col27"
    )
  )

  return(gp)
}

read_icb_data <- function() {
  # icb data from:
  # https://geoportal.statistics.gov.uk/search?sort=Date%20Created%7Ccreated%7Cdesc&tags=LUP_EXACT_SICBL_ICB_NHSER
  icb <- readr::read_csv(
    file = here::here(
      ".secret",
      "data",
      "index",
      "SICBL26_ICB26_NHSER26_EN_LU.csv"
    ),
    show_col_types = FALSE
  ) |>
    dplyr::rename(
      icb_code = ICB26CDH,
      icb_name = ICB26NM,
      icb_code_ods = ICB26CD,
      region_code = NHSER26CD,
      region_name = NHSER26NM
    )

  return(icb)
}

read_survey_spec <- function() {
  ss <- readxl::read_xlsx(
    path = here::here(".secret", "data", "index", "survey_spec.xlsx"),
    sheet = "combined"
  )
}

prepare_gp_lookup <- function() {
  gp <- read_gp_data()
  icb <- read_icb_data()

  df_rtn <-
    gp |>
    # select gp fields
    dplyr::select(
      # keys
      gp_id,
      icb_code,

      # details
      gp_name,
      gp_town
    ) |>
    # add in icb fields
    dplyr::left_join(
      y = icb |>
        dplyr::select(
          icb_code,
          icb_name,
          icb_code_ods,
          region_code,
          region_name
        ) |>
        dplyr::distinct(),
      by = "icb_code"
    )

  # return
  return(df_rtn)
}

# data cleansing --------------------------------------------------------------
clean_yn <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(levels = c("Yes", "No", "I don't know"), na = "-1")
}

clean_eq5d <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "I have no problems",
        "I have some problems",
        "I have a lot of problems"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_eq <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Very poor health",
        "Poor health",
        "Fair health",
        "Good health",
        "Very good health"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_agreement <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Strongly agree",
        "Agree",
        "Neutral",
        "Disagree",
        "Strongly disagree"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_satisfaction_score <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # extract the number
    stringr::str_extract(pattern = "^\\d+") |>
    # cast as integer
    as.integer()

  return(vec_rtn)
}

categorise_satisfaction_score <- function(vec) {
  vec_rtn <-
    # categorise scores
    dplyr::case_when(
      vec <= 3 ~ "Dissatisfied",
      vec <= 6 ~ "Neutral",
      vec <= 10 ~ "Satisfied",
      .default = NA_character_
    ) |>
    forcats::fct(levels = c("Dissatisfied", "Neutral", "Satisfied"))

  return(vec_rtn)
}

clean_hot_encoded <- function(vec) {
  vec_rtn <-
    # extract the response
    dplyr::case_when(
      vec == "-1" ~ NA_character_,
      stringr::str_starts(string = vec, pattern = "no") ~ "No",
      .default = "Yes"
    ) |>
    forcats::fct(levels = c("Yes", "No"), na = "-1")

  return(vec_rtn)
}

clean_happen_next <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Completely informed",
        "Mostly informed",
        "Somewhat informed",
        "Not very informed",
        "Not at all informed",
        "I don't know"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_work_together <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Yes, all worked well together",
        "Most worked well together",
        "Some worked well together",
        "No, they did not work well together",
        "I don't know"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_health_wellbeing <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Yes, definitely",
        "Yes, to some extent",
        "No, not at all",
        "I don't know"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_satisfaction <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Very satisfied",
        "Fairly satisfied",
        "Neither satisfied nor dissatisfied",
        "Fairly dissatisfied",
        "Very dissatisfied",
        "I don't know"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_health_improvement <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Move more",
        "Eat more healthily",
        "Improve sleep",
        "Improve my mental wellbeing (e.g. meditation/mindfulness, counselling)",
        "Connect more with others (e.g. friends, family, community groups)",
        "Reduce harmful substances (e.g. drink less alcohol, reduce smoking or vaping)",
        "None of the above",
        "I'm already doing everything I can"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_sexuality <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Heterosexual or straight",
        "Gay or lesbian",
        "Bisexual",
        "Other",
        "I would prefer not to say"
      ),
      na = "-1"
    )

  return(vec_rtn)
}

clean_yn_ns <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c("Yes", "No", "I don't know", "I would prefer not to say"),
      na = "-1"
    )
}

clean_ethnicity <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "English, Welsh, Scottish, Northern Irish or British",
        "Irish",
        "Gypsy or Irish Traveller",
        "Roma",
        "Any other White background",
        "White and Black Caribbean",
        "White and Black African",
        "White and Asian",
        "Any other Mixed/multiple ethnic background",
        "Indian",
        "Pakistani",
        "Bangladeshi",
        "Chinese",
        "Any other Asian background",
        "Caribbean",
        "African",
        "Any other Black, Black British, Caribbean or African background",
        "Arab",
        "Any other ethnic group",
        "I would prefer not to say"
      ),
      na = "-1"
    )
}

categorise_ethnicity <- function(vec) {
  vec_rtn <-
    dplyr::case_when(
      vec %in%
        c(
          "English, Welsh, Scottish, Northern Irish or British",
          "Irish",
          "Gypsy or Irish Traveller",
          "Roma",
          "Any other White background"
        ) ~ "White",
      vec %in%
        c(
          "White and Black Caribbean",
          "White and Black African",
          "White and Asian",
          "Any other Mixed/multiple ethnic background"
        ) ~ "Mixed or Multiple ethnic groups",
      vec %in%
        c(
          "Indian",
          "Pakistani",
          "Bangladeshi",
          "Chinese",
          "Any other Asian background"
        ) ~ "Asian or Asian British",
      vec %in%
        c(
          "Caribbean",
          "African",
          "Any other Black, Black British, Caribbean or African background"
        ) ~ "Black, Black British, Caribbean or African",
      vec %in%
        c(
          "Arab",
          "Any other ethnic group",
          "I would prefer not to say"
        ) ~ "Other ethnic group"
    ) |>
    forcats::fct(
      levels = c(
        "Asian or Asian British",
        "Black, Black British, Caribbean or African",
        "Mixed or Multiple ethnic groups",
        "Other ethnic group",
        "White"
      )
    )
}

clean_sex <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c("Female", "Male", "I would prefer not to say"),
      na = "No answer"
    )
}

clean_age <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "18 to 24",
        "25 to 34",
        "35 to 44",
        "45 to 54",
        "55 to 64",
        "65 to 74",
        "75 to 84",
        "85+"
      ),
      na = "-1"
    )
}

clean_frailty <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Intermediate",
        "High"
      ),
      na = "-1"
    )
}

clean_eq_vas <- function(vec) {
  # convert to integer
  vec_rtn <- vec |>
    as.integer() |>
    dplyr::replace_values(-1 ~ NA_integer_)

  return(vec_rtn)
}

clean_imd <- function(vec) {
  vec_rtn <- vec |>
    as.integer() |>
    dplyr::replace_values(0 ~ NA_integer_)
}

clean_source <- function(vec) {
  vec_rtn <- vec |>
    # remove additional whitespace
    stringr::str_squish() |>
    # convert to a factor
    forcats::fct(
      levels = c(
        "Online",
        "Paper"
      )
    )
}

convert_eq5d_text_to_value <- function(vec) {
  vec_rtn <-
    vec |>
    dplyr::recode_values(
      "I have no problems" ~ 1L,
      "I have some problems" ~ 2L,
      "I have a lot of problems" ~ 3L,
      default = 9
    ) |>
    as.integer()
}


# questions -------------------------------------------------------------------
q02_eq5d_plot <- function(df, ss, remove_nas = TRUE) {
  # list out the questions involved in the EQ-5D
  vec_q <- c(
    "patient_eq5d_1",
    "patient_eq5d_2",
    "patient_eq5d_3",
    "patient_eq5d_4",
    "patient_eq5d_5"
  )

  # validate inputs
  stopifnot(
    all(vec_q %in% names(df)),
    "weight" %in% names(df),
    "uid" %in% names(df)
  )

  # iterate over each question and summarise
  df_rtn <-
    purrr::map(
      .progress = "EQ5D_calculation",
      .x = vec_q,
      .f = \(.col) {
        # select fields and convert to survey object
        df_rtn <- df |>
          dplyr::select(uid, weight, question = dplyr::all_of(.col)) |>
          srvyr::as_survey_design(weights = weight)

        # summarise responses
        df_rtn <-
          df_rtn |>
          srvyr::group_by(question) |>
          srvyr::summarise(
            p = srvyr::survey_prop(na.rm = remove_nas, proportion = TRUE),
            # N = srvyr::survey_total(na.rm = remove_nas),
            n = srvyr::unweighted(srvyr::n(), na.rm = remove_nas)
          )
        tibble::tibble(col = .col, dat = list(df_rtn))
      }
    ) |>
    dplyr::bind_rows() |>
    tidyr::unnest(dat)

  # filter out non-responses if requested
  if (remove_nas) {
    df_rtn <-
      df_rtn |>
      dplyr::filter_out(is.na(question))
  }

  # add in survey metadata
  df_rtn <-
    df_rtn |>
    dplyr::left_join(
      y = ss,
      by = dplyr::join_by(x$col == y$column)
    ) |>
    dplyr::mutate(
      # convert questions to factor
      col = col |> forcats::fct(levels = vec_q),
      # remove unused factor levels in the responses
      question = question |> forcats::fct_drop()
    ) |>
    # order questions in the order presented in the questionnaire
    dplyr::arrange(col) |>
    dplyr::mutate(question_wording = forcats::fct_inorder(f = question_wording))

  # produce the plot
  p <-
    df_rtn |>
    dplyr::mutate(
      label_n = scales::number(
        x = n,
        scale = 1 / 1000,
        accuracy = 0.1,
        suffix = "k"
      ),
      label_p = scales::percent(x = p, accuracy = 1),
      label = glue::glue("{label_p}\n({label_n})")
    ) |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = p,
        y = stringr::str_wrap(question_wording, width = 40) |>
          forcats::fct() |>
          forcats::fct_rev(),
        fill = question
      )
    ) +
    ggplot2::geom_col() +
    ggplot2::geom_label(
      mapping = ggplot2::aes(label = label, x = 0),
      hjust = 0,
      nudge_x = 0.02,
      fill = "white",
      linewidth = 0,
      alpha = 0.8,
      size = 6
    ) +
    ggplot2::facet_wrap(
      facets = ~question,
      ncol = 4
    ) +
    ggplot2::theme_minimal(base_size = 18) +
    ggplot2::scale_fill_manual(
      values = c(
        "I have no problems" = "#2ed573",
        "I have some problems" = "#ffa502",
        "I have a lot of problems" = "#ff4757"
      )
    ) +
    ggplot2::labs(
      x = "",
      y = "",
      title = "Most respondents have some problems with daily living",
      subtitle = "EQ-5D-3L instrument of health",
      caption = "Bars show weighed proportions. Figures in brackets show unweighted respondent counts."
    ) +
    ggplot2::scale_x_continuous(label = scales::label_percent()) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank()
    )

  # return the results
  return(list(df = df_rtn, plot = p))
}

#' Calculate EQ-5D-3L healthstates
#'
#' @param df Tibble of survey data
#'
#' @returns Tibble containing the data in `df` with additional columns showing individual scores by EQ-5D domain:
#' - `MO` = Mobility
#' - `SC` = Looking after myself
#' - `UA` = Doing usual activities
#' - `PD` = Pain or discomfort
#' - `AD` = Feeling worried, sad or unhappy
#'
#' Additionaly:
#' - `eq5d_scores` = concatenated values from each of the domains, e.g. `11123`
#' - `eq5d_value` = the healthstate value (EQ-5D value) which reflects how good or bad a health state is according to the preferences of the general population of the UK.
q02_eq5d_healthstate <- function(df) {
  # instantiate a progress bar
  cli::cli_progress_message(msg = "EQ-5D-3L: preparing data (1m est)")

  # prepare data
  df_rtn <-
    df |>
    dplyr::mutate(
      # convert each response to a number
      MO = patient_eq5d_1 |> convert_eq5d_text_to_value(),
      SC = patient_eq5d_2 |> convert_eq5d_text_to_value(),
      UA = patient_eq5d_3 |> convert_eq5d_text_to_value(),
      PD = patient_eq5d_4 |> convert_eq5d_text_to_value(),
      AD = patient_eq5d_5 |> convert_eq5d_text_to_value(),

      # concatenate responses to form a score
      eq5d_scores = paste0(MO, SC, UA, PD, AD) |> as.integer(),
    )

  cli::cli_progress_message(msg = "EQ-5D-3L: calculating value (1m est)")
  # calculate EQ-5D scores
  df_rtn <-
    df_rtn |>
    dplyr::mutate(
      # convert the score to a UK-coded healthstate (1 = Good, < 0 = Bad)
      eq5d_value = eq5d::eq5d(
        scores = eq5d_scores,
        version = "3L",
        type = "TTO",
        country = "UK",
        ignore.invalid = TRUE
      )
    )

  # return
  return(df_rtn)
}
