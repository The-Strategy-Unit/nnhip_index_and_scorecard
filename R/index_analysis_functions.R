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

# dataframes ------------------------------------------------------------------
read_df <- function(reload = FALSE) {
  if (reload) {
    df <- reload_dataframe()
  } else {
    df <- load_dataframe()
  }
}

store_df <- function(df) {
  saveRDS(
    object = df,
    file = here::here(".secret", "data", "index", "index_data.rds")
  )
}

load_dataframe <- function() {
  df <- readRDS(file = here::here(".secret", "data", "index", "index_data.rds"))
}

reload_dataframe <- function() {
  #  load data
  df <- read_index_data()
  df_gp <- prepare_gp_lookup()
  ss <- read_survey_spec()

  # prepare the data
  df <-
    df |>
    janitor::clean_names() |>
    # clean up responses
    dplyr::mutate(
      # metadata
      uid = uid |> as.integer(),
      sex = clean_sex(sex),
      age = clean_age(age),
      age_num = age_num |> as.integer(),
      frailty = clean_frailty(frailty),
      source = clean_source(source),
      eq_vas = clean_eq_vas(eq_vas),
      imd_decile = clean_imd(imd_decile),
      imd_quintile = clean_imd(imd_quintile),
      # survey responses
      patient_unpaidcarer = clean_yn(patient_unpaidcarer),
      patient_eq5d_1 = clean_eq5d(patient_eq5d_1),
      patient_eq5d_2 = clean_eq5d(patient_eq5d_2),
      patient_eq5d_3 = clean_eq5d(patient_eq5d_3),
      patient_eq5d_4 = clean_eq5d(patient_eq5d_4),
      patient_eq5d_5 = clean_eq5d(patient_eq5d_5),
      patient_eq = clean_eq(patient_eq),
      patient_healthconfsc_1 = clean_agreement(patient_healthconfsc_1),
      patient_healthconfsc_2 = clean_agreement(patient_healthconfsc_2),
      patient_healthconfsc_3 = clean_agreement(patient_healthconfsc_3),
      patient_healthconfsc_4 = clean_agreement(patient_healthconfsc_4),
      patient_wellby = clean_satisfaction_score(patient_wellby),
      patient_wellby_cat = categorise_satisfaction_score(vec = patient_wellby),
      patient_last2month3 = clean_hot_encoded(patient_last2month3),
      patient_last2month4 = clean_hot_encoded(patient_last2month4),
      patient_last2month5 = clean_hot_encoded(patient_last2month5),
      patient_last2month6 = clean_hot_encoded(patient_last2month6),
      patient_last2month7 = clean_hot_encoded(patient_last2month7),
      patient_last2month8 = clean_hot_encoded(patient_last2month8),
      patient_last2month9 = clean_hot_encoded(patient_last2month9),
      patient_last2month10 = clean_hot_encoded(patient_last2month10),
      patient_happennext = clean_happen_next(patient_happennext),
      patient_worktogether = clean_work_together(patient_worktogether),
      patient_coordinator = clean_yn(patient_coordinator),
      patient_healthandwellbeing = clean_health_wellbeing(
        patient_healthandwellbeing
      ),
      patient_satisfaction = clean_satisfaction(patient_satisfaction),
      patient_healthimprovement = clean_health_improvement(
        patient_healthimprovement
      ),
      aboutyou_sexuality = clean_sexuality(aboutyou_sexuality),
      aboutyou_ltc = clean_yn_ns(aboutyou_ltc),
      aboutyou_employment3 = clean_hot_encoded(aboutyou_employment3),
      aboutyou_employment4 = clean_hot_encoded(aboutyou_employment4),
      aboutyou_employment5 = clean_hot_encoded(aboutyou_employment5),
      aboutyou_employment6 = clean_hot_encoded(aboutyou_employment6),
      aboutyou_employment7 = clean_hot_encoded(aboutyou_employment7),
      aboutyou_employment8 = clean_hot_encoded(aboutyou_employment8),
      aboutyou_employment9 = clean_hot_encoded(aboutyou_employment9),
      aboutyou_employment10 = clean_hot_encoded(aboutyou_employment10),
      aboutyou_employment11 = clean_hot_encoded(aboutyou_employment11),
      aboutyou_ethnicity = clean_ethnicity(aboutyou_ethnicity),
      aboutyou_ethnicity_cat = categorise_ethnicity(aboutyou_ethnicity),
      aboutyou_followup = clean_yn(aboutyou_followup)
    ) |>
    # drop some fields that contain no useful information
    dplyr::select(-c(patient_last2month11, aboutyou_employment12)) |>
    # join in some gp-based geography
    dplyr::left_join(
      y = df_gp,
      by = dplyr::join_by(x$gp_code == y$gp_id)
    ) |>
    # calculate EQ-5D-3L values (health states)
    q02_eq5d_healthstate()

  # save the data for future reloading
  store_df(df = df)

  # return
  return(df)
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

# storing analyses ------------------------------------------------------------
save_plot <- function(p, filename, height = 20) {
  path_base <- here::here(
    ".secret",
    "data",
    "index",
    "analysis_resources"
  )

  saveRDS(
    object = p,
    file = file.path(path_base, glue::glue("{filename}.rds"))
  )

  ggplot2::ggsave(
    plot = p,
    filename = file.path(path_base, glue::glue("{filename}.svg")),
    units = "cm",
    width = 40,
    height = height
  )

  return(invisible(filename))
}

load_plot <- function(filename, type = c("svg", "rds")) {
  type <- match.arg(type)

  path_base <- here::here(
    ".secret",
    "data",
    "index",
    "analysis_resources"
  )

  if (type == "svg") {
    return(
      file.path(path_base, glue::glue("{filename}.svg"))
    )
  }

  readRDS(
    file = file.path(path_base, glue::glue("{filename}.rds"))
  )
}

# convenience functions -------------------------------------------------------
# format a number for display with thresholds and accuracy rounding, e.g.
# 5 = "n<=10"
# 11 = "n=11"
# 134 = "n=134"
# 1500 = "n=1.5k"
# 328323 = "n=328.3k"
nnhip_pretty_num <- function(vec, threshold = 10, accuracy = 0.1) {
  vec_rtn <- dplyr::case_when(
    # suppress values
    vec <= threshold ~ paste0("n<=", threshold),
    # low numbers
    vec < 1000 ~ paste0("n=", scales::number(x = vec, accuracy = 1)),
    # all other numbers
    .default = paste0(
      "n=",
      scales::number(
        x = vec,
        accuracy = accuracy,
        scale = 1 / 1000,
        suffix = "k"
      )
    )
  )

  return(vec_rtn)
}


#' Summarise weighted survey responses for one or more question
#'
#' @description
#' Calculates weighted proportions and unweighted response counts for each response category within a set of survey quseions using a survey design object created from the supplied weights.
#'
#' @param df A tibble of data containing survey responses, a `weight` column, and a unique identifier column named `uid`
#' @param ss A tibble containing the survey specification linking question name to a full description of the question as presented in the survey
#' @param remove_nas Logical. If `TRUE` (default), missing responses are excluded from proportion and count calculations
#' @param vec_q Character vector of column names identifying the survey questions to summarise
#'
#' @returns A tibble with one row per response category per question containing:
#' - `col` Question column name
#' - `question` Response category
#' - `p` Weighted proportion of respondents selecting the category
#' - `n` Unweighted count of respondents selecting the category
#'
#' @details Survey weights are taken from the `weight` column and applied using `srvyr::as_survey_design()`
summarise_by_question <- function(df, ss, remove_nas = TRUE, vec_q = NULL) {
  # validate inputs
  stopifnot(
    all(vec_q %in% names(df)),
    "weight" %in% names(df),
    "uid" %in% names(df)
  )

  # convert to a survey object
  df_srvy <- df |> srvyr::as_survey_design(weights = weight)

  # iterate over each question and summarise
  df_rtn <-
    purrr::map(
      .progress = "Summarising by group",
      .x = vec_q,
      .f = \(.col) {
        # select fields and summarise by each level
        df_rtn <- df_srvy |>
          srvyr::select(uid, weight, question = dplyr::all_of(.col)) |>
          srvyr::group_by(question) |>
          srvyr::summarise(
            p = srvyr::survey_prop(na.rm = remove_nas, proportion = TRUE),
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

  # return the tibble
  return(df_rtn)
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

  # get a summary of responses by each factor level
  df_rtn <- summarise_by_question(
    df = df,
    ss = ss,
    remove_nas = remove_nas,
    vec_q = vec_q
  )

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

# show a stacked bar chart showing the proportions of respondents with:
# - no problems on any dimension,
# - severe problems on all dimensions
# - those with problems on at least one dimension
# The plot is annotated with labels, proportions and number of respondents
q02_eq5d_extremes <- function(df) {
  # get a summary table with the data
  df <- df |>
    dplyr::mutate(
      eq5d_cat = dplyr::case_when(
        eq5d_scores == 11111 ~ "No problems on any dimension",
        eq5d_scores == 33333 ~ "Severe problems on all dimensions",
        .default = "Problems on at least one dimension"
      ) |>
        forcats::fct(
          levels = c(
            "No problems on any dimension",
            "Problems on at least one dimension",
            "Severe problems on all dimensions"
          )
        )
    ) |>
    srvyr::as_survey_design(weights = weight) |>
    srvyr::group_by(eq5d_cat) |>
    srvyr::summarise(
      # n = srvyr::survey_total(vartype = NULL),
      n = srvyr::unweighted(srvyr::n()),
      p = srvyr::survey_prop(vartype = NULL)
    ) |>
    srvyr::ungroup() |>
    dplyr::mutate(label = scales::percent(x = p, accuracy = 0.1))

  # plot this
  p <- df |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(y = p, x = "", fill = eq5d_cat)
    ) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(
      values = c(
        "No problems on any dimension" = "#2ed573",
        "Problems on at least one dimension" = "#ecf0f1",
        "Severe problems on all dimensions" = "#ff4757"
      )
    ) +
    # annotate red
    ggplot2::annotate(
      geom = "text",
      y = 0.1,
      x = 1.5,
      label = "Severe problems on all dimensions\n(5.0%, 12.0k respondents)",
      hjust = 0,
      size = 8
    ) +
    ggplot2::annotate(
      geom = "curve",
      x = 1.5,
      y = 0.1,
      xend = 1.4,
      yend = 0.03,
      arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm")),
      curvature = -0.4
    ) +
    # annotate green
    ggplot2::annotate(
      geom = "text",
      y = 0.9,
      x = 0.5,
      label = "No problems on any dimension\n(6.5%, 22.1k respondents)",
      hjust = 1,
      size = 8
    ) +
    ggplot2::annotate(
      geom = "curve",
      x = 0.5,
      y = 0.9,
      xend = 0.6,
      yend = 0.97,
      arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm")),
      curvature = -0.4
    ) +
    # annotate grey
    ggplot2::annotate(
      geom = "text",
      label = "Problems on at least one dimension\n(88.5%, 260.0k respondents)",
      x = 1,
      y = 0.5,
      size = 8
    ) +
    ggplot2::theme_void(base_size = 16) +
    ggplot2::theme(legend.position = "none") +
    ggplot2::labs(
      title = "Very few respondents were at either extreme of the EQ-5D scale",
      caption = "Proportions are weighted, counts of respondents show unweighted respondent counts"
    )

  # return
  return(list(df = df, plot = p))
}

q02_eq5d_distribution_plot <- function(
  df,
  group_var = NULL,
  str_title = NULL,
  str_subtitle = NULL,
  title_wrap = 120,
  y_val = 1.8
) {
  # construct a title (if not already supplied)
  if (is.null(str_title)) {
    if (is.null(group_var)) {
      str_title <- "Density plot of EQ-5D-3L health utility values"
    } else {
      str_title <- glue::glue(
        "Density plot of EQ-5D-3L utility values by {group_var}"
      )
    }
  }
  str_title <- stringr::str_wrap(string = str_title, width = title_wrap)

  # construct a subtitle (if not already supplied)
  if (is.null(str_subtitle)) {
    str_subtitle <- NULL
  } else if (identical(str_subtitle, "default")) {
    str_subtitle <- "EQ-5D-3L health states can be summarised by a single number (EQ-5D-3L value) which reflects how good or bad a health state is according to the preferences of the general population"
    str_subtitle <- stringr::str_wrap(string = str_subtitle, width = title_wrap)
  } else {
    str_subtitle <- stringr::str_wrap(string = str_subtitle, width = title_wrap)
  }

  # add a count to the label in `group_var` (if supplied)
  if (!is.null(group_var)) {
    df <-
      df |>
      # create a temporary grouping variable
      dplyr::mutate(.group = .data[[group_var]]) |>
      # calculate the number of respondents per group
      dplyr::mutate(
        n_count = dplyr::n() |> nnhip_pretty_num(),
        .by = .group
      ) |>
      # create a factor with the counts included in the level
      dplyr::arrange(.group) |>
      dplyr::mutate(
        group_var_new = forcats::fct_inorder(
          f = glue::glue("{.group} ({n_count})")
        )
      )
  }

  # define grouping variables for the summary table
  # grouping_vars <- c(group_var, "eq5d_band")
  grouping_vars <- c("group_var_new", "eq5d_band")

  # calculate how many people are in each category - this will be used
  # to provide summary figures in each eq5d_band in the chart
  eq5d_summary <-
    df |>
    dplyr::filter(!is.na(eq5d_value)) |>
    dplyr::mutate(
      eq5d_band = cut(
        eq5d_value,
        breaks = c(-Inf, 0, 0.5, Inf),
        labels = c("block1", "block2", "block3")
      )
    ) |>
    srvyr::as_survey_design(weights = weight) |>
    srvyr::group_by(srvyr::across(dplyr::any_of(grouping_vars))) |>
    srvyr::summarise(
      n = srvyr::survey_total(vartype = NULL),
      p = srvyr::survey_mean(vartype = NULL)
    ) |>
    srvyr::ungroup() |>
    dplyr::mutate(
      # prepare labels
      p_c = scales::percent(p, accuracy = 0.1),
      label = glue::glue("{p_c} of respondents"),
      # prepare locations
      y_pos = y_val,
      x_pos = dplyr::recode_values(
        x = eq5d_band,
        "block1" ~ -0.29,
        "block2" ~ 0.25,
        "block3" ~ 0.75,
        default = 1
      ),
      weight = 1
    )

  # plot the density plot
  p <-
    df |>
    # remove null values (where we have incomplete information)
    dplyr::filter(!is.na(eq5d_value)) |>
    ggplot2::ggplot(mapping = ggplot2::aes(x = eq5d_value, weight = weight)) +
    # add reference lines at 0 and 0.5
    ggplot2::geom_vline(xintercept = 0, colour = "#b71540", alpha = 0.5) +
    ggplot2::geom_vline(xintercept = 0.5, colour = "#079992", alpha = 0.5) +
    # add text describing the proportion of respondents in each group
    ggplot2::geom_text(
      data = eq5d_summary,
      mapping = ggplot2::aes(x = x_pos, y = y_pos, label = label)
    ) +
    # add the density curve
    ggplot2::geom_density(fill = "#6a89cc", alpha = 0.6) +
    ggplot2::scale_x_continuous(
      breaks = c(min(df$eq5d_value, na.rm = TRUE), 0, 0.5, 1),
      labels = c(
        min(df$eq5d_value, na.rm = TRUE) |> round(digits = 1),
        0,
        0.5,
        1.0
      )
    ) +
    ggplot2::theme_minimal(base_size = 16) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      x = "EQ-5D-3L Value",
      y = "",
      title = str_title,
      subtitle = str_subtitle,
      caption = "Density plot of weighted EQ-5D-3L values with weighted proportions by arbitrary thresholds of 0.0 and 0.5"
    )

  # facet wrap if group_var provided
  if (!is.null(group_var)) {
    p <- p +
      ggplot2::facet_wrap(
        facets = ggplot2::vars(group_var_new),
        ncol = 1
      ) +
      ggplot2::theme(
        strip.text = ggplot2::element_text(
          size = 16,
          face = "bold",
          hjust = 0,
          lineheight = 0.8
        ),
        strip.placement = "inside"
      )
  }

  # return the plot
  return(list(df = eq5d_summary, plot = p))
}

# make a histogram of eq-vas scores to illustrate the distribution
# optional emphasis on either whole numbers "whole" or on intermediate
# numbers "small"
q03_eqvas_hist <- function(df, emphasis = c(NULL, "whole", "small")) {
  match.arg(arg = emphasis)

  # prepare df
  df <- df |> dplyr::filter(!is.na(eq_vas))

  # emphasise parts, as required
  if (is.null(emphasis)) {
    df <- df |> dplyr::mutate(emphasis = TRUE)
  } else if (emphasis == "whole") {
    df <- df |>
      dplyr::mutate(emphasis = eq_vas %in% seq(from = 0, to = 100, by = 10))
  } else if (emphasis == "small") {
    df <- df |>
      dplyr::mutate(emphasis = !eq_vas %in% seq(from = 0, to = 100, by = 5))
  }

  # construct the plot
  p <- df |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(x = eq_vas, weight = weight, fill = emphasis)
    ) +
    ggplot2::geom_histogram(binwidth = 1) +
    ggplot2::scale_fill_manual(
      values = c("TRUE" = "#6a89cc", "FALSE" = "#ecf0f1")
    ) +
    ggplot2::theme_minimal(base_size = 16) +
    ggplot2::scale_x_continuous(breaks = seq(from = 0, to = 100, by = 10)) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(scale = 1 / 1000, suffix = "k")
    ) +
    ggplot2::theme(
      panel.grid.minor.y = ggplot2::element_blank(),
      legend.position = "none"
    ) +
    ggplot2::labs(
      x = "EQ VAS score",
      y = "Number of responses",
      title = "Respondents tended to rate their health using round-number EQ-VAS scores",
      caption = "Histogram of weighted EQ-VAS scores."
    )

  return(p)
}

# produce a heatmap showing correlation between eq-5d utility score
# and eq-vas score. Optional trendline (se = TRUE)
q03_eq5d_eqvas_heatmap <- function(
  df,
  type = c("point", "heatmap"),
  se = FALSE,
  str_title = ""
) {
  # validate parameters
  type <- match.arg(type)

  # if scatterplot, then sample from the data to avoid large file sizes
  if (type == "point") {
    df <- df |> dplyr::slice_sample(prop = 0.01)
  }

  # start the plot
  p <-
    df |>
    # remove any records with blank values
    dplyr::filter(!is.na(eq5d_value), !is.na(eq_vas)) |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(x = eq5d_value, y = eq_vas)
    ) +
    ggplot2::theme_minimal(base_size = 16) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "none"
    ) +
    ggplot2::labs(
      x = "EQ-5D utility value",
      y = "EQ VAS score",
      title = stringr::str_wrap(str_title, width = 120)
    )

  # decide on the type of plot
  if (type == "point") {
    p <- p +
      ggplot2::geom_point(size = 8, alpha = 0.05)
  } else if (type == "heatmap") {
    p <- p +
      ggplot2::geom_bin2d(bins = list(x = 55, y = 35)) +
      ggplot2::scale_fill_gradient(
        low = "#ffffff",
        high = "#6a89cc",
        na.value = "#fff"
      )
  }

  # decide whether to add a trendline
  if (se == TRUE) {
    p <- p +
      ggplot2::geom_smooth(
        method = "gam",
        formula = y ~ s(x, bs = "cs"),
        se = TRUE,
        colour = "#6a89cc",
        linewidth = 3,
        alpha = 0.5
      )
  }

  return(p)
}


q03_eqvas_distribution_plot <- function(
  df,
  group_var = NULL,
  str_title = NULL,
  title_wrap = 120,
  y_val = 1.8
) {
  # construct a title (if not already supplied)
  if (is.null(str_title)) {
    if (is.null(group_var)) {
      str_title <- "Density plot of EQ-VAS scores"
    } else {
      str_title <- glue::glue(
        "Density plot of EQ-VAS scores by {group_var}"
      )
    }
  }
  str_title <- stringr::str_wrap(string = str_title, width = title_wrap)

  # add a count to the label in `group_var` (if supplied)
  if (!is.null(group_var)) {
    df <-
      df |>
      # calculate the number of respondents per group
      dplyr::mutate(
        n_count = dplyr::n() |> nnhip_pretty_num(),
        .by = .data[[group_var]]
      ) |>
      # create a factor with the counts included in the level
      dplyr::arrange(.data[[group_var]]) |>
      dplyr::mutate(
        group_var_new = forcats::fct_inorder(
          f = glue::glue("{.data[[group_var]]} ({n_count})")
        )
      )
  }

  # define grouping variables for the summary table
  grouping_vars <- c("group_var_new", "eqvas_band")

  # calculate how many people are in each category - this will be used
  # to provide summary figures in each eq5d_band in the chart
  eqvas_summary <-
    df |>
    dplyr::filter(!is.na(eq_vas)) |>
    dplyr::mutate(
      eqvas_band = cut(
        eq_vas,
        breaks = c(-Inf, 50, Inf),
        labels = c("Below 50", "50 and above")
      )
    ) |>
    srvyr::as_survey_design(weights = weight) |>
    srvyr::group_by(srvyr::across(dplyr::any_of(grouping_vars))) |>
    srvyr::summarise(
      n = srvyr::survey_total(vartype = NULL),
      p = srvyr::survey_mean(vartype = NULL)
    ) |>
    srvyr::ungroup() |>
    dplyr::mutate(
      # prepare labels
      p_c = scales::percent(p, accuracy = 0.1),
      label = glue::glue("{p_c} of respondents"),
      # prepare locations
      y_pos = y_val,
      x_pos = dplyr::recode_values(
        x = eqvas_band,
        "Below 50" ~ 25,
        "50 and above" ~ 75,
        default = 1
      ),
      weight = 1
    )

  # plot the density plot
  p <-
    df |>
    # remove null values (where we have incomplete information)
    dplyr::filter(!is.na(eq_vas)) |>
    ggplot2::ggplot(mapping = ggplot2::aes(x = eq_vas, weight = weight)) +
    # add reference line
    ggplot2::geom_vline(xintercept = 50, colour = "#b71540", alpha = 0.5) +
    # add text describing the proportion of respondents in each group
    ggplot2::geom_text(
      data = eqvas_summary,
      mapping = ggplot2::aes(x = x_pos, y = y_pos, label = label)
    ) +
    # add the density curve
    ggplot2::geom_density(fill = "#6a89cc", alpha = 0.6, adjust = 1) +
    ggplot2::scale_x_continuous(
      breaks = c(0, 50, 100),
      labels = c(0, 50, 100)
    ) +
    ggplot2::theme_minimal(base_size = 16) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      x = "EQ-VAS Score",
      y = "",
      title = str_title,
      # subtitle = str_subtitle,
      caption = "Density plot of weighted EQ-VAS scores with weighted proportions by arbitrary threshold of 50"
    )

  # facet wrap if group_var provided
  if (!is.null(group_var)) {
    p <- p +
      ggplot2::facet_wrap(
        # facets = ggplot2::vars(.data[[group_var]]),
        facets = ggplot2::vars(group_var_new),
        ncol = 1
      ) +
      ggplot2::theme(
        strip.text = ggplot2::element_text(
          size = 16,
          face = "bold",
          hjust = 0,
          lineheight = 0.8
        ),
        strip.placement = "inside"
      )
  }

  # return the plot
  return(list(df = eqvas_summary, plot = p))
}
