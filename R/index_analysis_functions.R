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

store_data <- function(object = NULL, filename = NULL) {
  stopifnot(!is.null(object), !is.null(filename))
  saveRDS(
    object = object,
    file = here::here(".secret", "data", "index", glue::glue("{filename}.rds"))
  )
  return(invisible(TRUE))
}
load_data <- function(filename = NULL) {
  stopifnot(!is.null(filename))
  obj <- readRDS(here::here(
    ".secret",
    "data",
    "index",
    glue::glue("{filename}.rds")
  ))

  return(obj)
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
save_plot <- function(p, filename, height = 20, save_rds = TRUE) {
  path_base <- here::here(
    ".secret",
    "data",
    "index",
    "analysis_resources"
  )

  if (save_rds) {
    saveRDS(
      object = p,
      file = file.path(path_base, glue::glue("{filename}.rds"))
    )
  }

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


#' Summarise weighted survey responses for one or more questions
#'
#' @description
#' Calculates weighted proportions and unweighted response counts for one or more survey questions using respondent weights stored in the `weight` column. Results may be optionally stratified by a grouping variable.
#'
#' @param df A tibble of data containing survey responses, a numeric `weight` column, and a unique identifier column named `uid`
#' @param ss A tibble containing the survey specification linking question name to a full description of the question as presented in the survey
#' @param remove_nas Logical. If `TRUE` (default), missing responses are excluded from proportion and count calculations
#' @param vec_q Character vector of column names identifying the survey questions to summarise
#' @param group_var Optional character scalar naming a variable by which to stratify results. If `NULL` (default), overall summaries are returned. If supplied, results are calculated separately for each level of the grouping variable and returned in a column named `group`.
#'
#' @returns A tibble with one row per response category per question containing:
#' - `col` Question column name
#' - `question` Response category
#' - `group` Grouping level when `group_var` is supplied
#' - `p` Weighted proportion
#' - `n` Unweighted response count
#' - `question_wording` Question wording from the survey specification
#'
#' @details Survey weights are taken from the `weight` column and applied using `srvyr::as_survey_design()`
summarise_by_question <- function(
  df,
  ss,
  remove_nas = TRUE,
  vec_q = NULL,
  group_var = NULL,
  vartype = "se"
) {
  # validate inputs
  stopifnot(
    all(vec_q %in% names(df)),
    "weight" %in% names(df),
    "uid" %in% names(df),
    is.null(group_var) || group_var %in% names(df)
  )

  # convert to a survey object
  df_srvy <- df |> srvyr::as_survey_design(weights = weight)

  # drop nas if requested
  if (remove_nas) {
    df_srvy <- df_srvy |> srvyr::drop_na(dplyr::any_of(group_var))
  }

  # iterate over each question and summarise
  df_rtn <-
    purrr::map(
      .progress = "Summarising by group",
      .x = vec_q,
      .f = \(.col) {
        # select fields and summarise by each level
        # a) without a `group_var`
        if (is.null(group_var)) {
          df_rtn <- df_srvy |>
            srvyr::select(uid, weight, question = dplyr::all_of(.col)) |>
            srvyr::group_by(question)
        } else {
          # b) with a `group_var`
          df_rtn <- df_srvy |>
            srvyr::select(
              uid,
              weight,
              question = dplyr::all_of(.col),
              group = dplyr::any_of(group_var)
            ) |>
            srvyr::group_by(group, question)
        }

        # summarise the results by the group
        df_rtn <- df_rtn |>
          srvyr::summarise(
            p = srvyr::survey_prop(
              na.rm = remove_nas,
              proportion = TRUE,
              vartype = vartype
            ),
            n = srvyr::unweighted(srvyr::n(), na.rm = remove_nas)
          ) |>
          srvyr::ungroup()

        # create a tibble to output the results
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

#' Create diverging stacked bar charts for Health Confidence / Patient Activation questions
#'
#' @description
#' Produces a divergin stacked bar chart showing responses to the four Health Confidence questions (`patient_healthconfsc_1` to `patient_healthconfsc_4`). Responses are summarised into percentages and displayed as disagree, neutral and agree distributions. Optionally facets results by a grouping variable.
#'
#' @param df Survey response data
#' @param ss Survey design object
#' @param remove_nas Logical. Should missing responses be removed?
#' @param bar_height Proportionate height of plotted bars (0-1)
#' @param nudge_x_strongdisagree Horizontal adjustment for the "Strongly disagree" response label
#' @param colour_palette_control Three-point colour palette used to derive response colours (disagree, neutral, agree)
#' @param str_title, str_subtitle, str_caption Plot title, subtitle and caption.
#' @param group_var Optional grouping variable used for subgroup analysis
#' @param nudge_y_labels Vertical adjustment for the response category labels
#'
#' @return A list containing:
#' - `df` Summary data used for plotting
#' - `df_main` Prepared data for the diverging bar chart
#' - `df_neutral` Prepared data for the neutral response bar chart
#' - `plot` Combined patchwork plot
#' - `plot_main` Main diverging bar chart
#' - `plot_neutral` Neutral response bar chart
#'
#' @seealso [Diverging Bar Charts](https://albert-rapp.de/posts/ggplot2-tips/22_diverging_bar_plot/22_diverging_bar_plot)
q04_healthconf_plot <- function(
  df,
  ss,
  remove_nas = TRUE,
  bar_height = 0.8,
  nudge_x_strongdisagree = 3,
  colour_palette_control = c("#f39c12", "#bdc3c7", "#3498db"),
  df_summary = NULL,
  str_title = NULL,
  str_subtitle = NULL,
  str_caption = NULL,
  group_var = NULL,
  # facet_on_group = FALSE,
  nudge_y_labels = 0.7
) {
  # list out the questions involved in health confidence / patient activation
  vec_q <- c(
    "patient_healthconfsc_1",
    "patient_healthconfsc_2",
    "patient_healthconfsc_3",
    "patient_healthconfsc_4"
  )

  # validate inputs
  stopifnot(
    all(vec_q %in% names(df)),
    "weight" %in% names(df),
    "uid" %in% names(df)
  )

  # decide whether to facet the plot
  facet_on_group <- !is.null(group_var)

  # prepare the colour palette
  # take the colours provided as parameters and adjust them for use
  colour_palette <- c(
    "Strongly disagree" = colour_palette_control[1] |>
      colorspace::darken(amount = 0.2),
    "Disagree" = colour_palette_control[1] |>
      colorspace::lighten(amount = 0.5) |>
      colorspace::desaturate(amount = 0.5),
    "Neutral" = colour_palette_control[2],
    "Agree" = colour_palette_control[3] |>
      colorspace::lighten(amount = 0.5) |>
      colorspace::desaturate(amount = 0.5),
    "Strongly agree" = colour_palette_control[3] |>
      colorspace::darken(amount = 0.2)
  )

  # produce slightly darker shades for the response titles
  colour_palette_titles <- colour_palette |> colorspace::darken(amount = 0.3)

  # get a summary of responses by each factor level
  # if summary data not provided then calculate it
  if (is.null(df_summary)) {
    df_summary <- summarise_by_question(
      df = df,
      ss = ss,
      remove_nas = remove_nas,
      vec_q = vec_q,
      group_var = group_var
    )
  }

  # ensure there is always a `group` variable
  if (!facet_on_group) {
    df_summary <- df_summary |> dplyr::mutate(group = factor("Overall"))
  }

  # decide what to use for the y-axis variable:
  # if `group_var` is provided, use "group"; otherwise, use the "question_wording" variable
  y_var <- if (is.null(group_var)) "question_wording" else "group"

  # prepare data
  df_summary_prep <- df_summary |>
    dplyr::mutate(
      # sort question in reverse (Strongly disagree -> Strongly agree)
      question = forcats::fct_rev(f = question),
      # question_wording = forcats::fct_rev(f = question_wording),

      # set the y_variable
      y_variable = .data[[y_var]] |> forcats::fct_rev(),

      # convert p to a percentage
      p = p * 100,

      # round the percentage number for reporting
      p_round = round(p, digits = 0),

      # format the question for adding as a legend (with line breaks)
      question_formatted = forcats::fct_relabel(.f = question, .fun = \(.x) {
        stringr::str_replace_all(string = .x, pattern = " ", replacement = "\n")
      })
    ) |>
    dplyr::arrange(y_variable, col, question)

  # main plot ---
  # decide what the grouping variables are
  if (facet_on_group) {
    group_vars <- c("col", "group")
  } else {
    group_vars <- c("col")
  }
  # prepare data for the main plot
  df_main <- df_summary_prep |>
    # remove 'Neutral' responses
    dplyr::filter_out(question %in% c("Neutral")) |>
    # calculate coordinates for each bar
    dplyr::mutate(
      middle_shift = sum(p[question %in% c("Strongly disagree", "Disagree")]),
      lagged_p = dplyr::lag(p, default = 0),
      left = cumsum(lagged_p) - middle_shift,
      right = cumsum(p) - middle_shift,
      middle_point = (left + right) / 2,
      width = right - left,
      .by = dplyr::any_of(group_vars)
    ) |>
    # dplyr::arrange(group_vars) |>
    dplyr::mutate(
      # produce a label for the net percentage sentiment (disagree)
      label_net_left = abs(left) |> round(digits = 0),

      # produce a label for the net percentage sentiment (agree)
      label_net_right = abs(right) |> round(digits = 0),

      # manually adjust the horizontal position for response labels
      # i.e. "Strongly disagree" needs extra space, so move it left
      question_labels_position = dplyr::case_when(
        question == "Strongly disagree" ~ left - nudge_x_strongdisagree,
        .default = middle_point
      )
    )

  # main plot showing diverging stacked
  p_main <- df_main |>
    ggplot2::ggplot() +
    ggplot2::geom_tile(
      mapping = ggplot2::aes(
        x = middle_point,
        y = y_variable,
        width = width,
        fill = question
      ),
      height = bar_height
    ) +

    # label outer category
    ggplot2::geom_text(
      data = df_main |>
        dplyr::filter(stringr::str_detect(
          string = question,
          pattern = "Strongly"
        )),
      mapping = ggplot2::aes(
        x = middle_point,
        y = y_variable,
        label = p_round
      ),
      size = 6,
      fontface = "bold",
      colour = "white",
      family = "sans"
    ) +

    # label NET left
    ggplot2::geom_text(
      data = df_main |> dplyr::filter(question == "Strongly disagree"),
      mapping = ggplot2::aes(
        x = left,
        y = y_variable,
        label = label_net_left
      ),
      family = "sans",
      hjust = 1,
      nudge_x = -1,
      size = 6,
      fontface = "bold"
    ) +

    # label NET right
    ggplot2::geom_text(
      data = df_main |> dplyr::filter(question == "Strongly agree"),
      mapping = ggplot2::aes(
        x = right,
        y = y_variable,
        label = label_net_right
      ),
      family = "sans",
      hjust = 0,
      nudge_x = 1,
      size = 6,
      fontface = "bold"
    ) +

    # label response categories
    ggplot2::geom_text(
      data = df_main |>
        dplyr::filter(col == vec_q[1]) |>
        dplyr::slice_tail(n = 4),
      mapping = ggplot2::aes(
        x = question_labels_position,
        y = y_variable,
        label = question_formatted,
        colour = question
      ),
      nudge_y = nudge_y_labels,
      size = 5,
      family = "sans",
      fontface = "bold",
      vjust = 1,
      lineheight = 0.9
    ) +

    # add zero line
    ggplot2::geom_vline(xintercept = 0, colour = "#686f73", linewidth = 0.75) +

    # theming
    ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(
        size = 14,
        face = "bold",
        hjust = 0
      ),
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, vjust = 1),
      panel.grid = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      panel.spacing = ggplot2::unit(0, "pt")
    ) +
    ggplot2::scale_fill_manual(values = colour_palette) +
    ggplot2::scale_colour_manual(values = colour_palette_titles) +

    # scales
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = c(5, 5))) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.75))

  # Neutral plot ---
  # prepare data for the neutral plot
  df_neutral <- df_summary_prep |>
    # keep just the neutral responses
    dplyr::filter(question %in% c("Neutral"))

  # produce the neutral plot
  p_neutral <- df_neutral |>
    ggplot2::ggplot() +
    # plot the bars
    ggplot2::geom_col(
      mapping = ggplot2::aes(y = y_variable, x = p, fill = question),
      width = bar_height
    ) +

    # add percentage labels
    ggplot2::geom_text(
      mapping = ggplot2::aes(y = y_variable, x = p, label = p_round),
      size = 6,
      colour = "black",
      family = "sans",
      nudge_x = 4
    ) +

    # add "Neutral" label above the bars
    ggplot2::geom_text(
      data = df_neutral |>
        dplyr::filter(col == vec_q[1]) |>
        dplyr::slice_tail(n = 1),
      mapping = ggplot2::aes(
        x = 0,
        y = y_variable,
        label = question_formatted,
        colour = question
      ),
      nudge_y = nudge_y_labels,
      size = 5,
      family = "sans",
      fontface = "bold",
      vjust = 1,
      hjust = 0,
      lineheight = 0.9
    ) +
    # theming
    ggplot2::theme_minimal(base_size = 18) +
    ggplot2::scale_fill_manual(values = colour_palette) +
    ggplot2::scale_colour_manual(values = colour_palette_titles) +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      panel.spacing = ggplot2::unit(0, "pt")
    ) +
    # scales
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = c(0, 5))) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.75))

  # facet plots if requested ---
  if (facet_on_group & "group" %in% names(df_summary)) {
    # facet the main plot
    p_main <- p_main +
      ggplot2::facet_grid(
        rows = ggplot2::vars(
          question_wording |>
            forcats::fct_relabel(.fun = \(.x) {
              stringr::str_wrap(string = .x, width = 15)
            })
        ),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      )

    # facet the neutral plot
    p_neutral <- p_neutral +
      ggplot2::facet_grid(
        rows = ggplot2::vars(
          question_wording |>
            forcats::fct_relabel(.fun = \(.x) {
              stringr::str_wrap(string = .x, width = 15)
            })
        ),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      )
  }

  # combine plots ready for output ---
  # calculate proportionate widths
  df_widths <-
    df_summary |>
    dplyr::mutate(
      # round for simplicity
      p_round = round(p * 100, digits = 0),

      # make negative
      p_round = dplyr::case_when(
        stringr::str_detect(
          string = stringr::str_to_lower(question),
          pattern = "disagree"
        ) ~ -p_round,
        .default = p_round
      ),

      # find min and max
      min_x = min(p_round, na.rm = TRUE),
      max_x = max(p_round, na.rm = TRUE),
      width = max_x - min_x
    ) |>
    dplyr::select(question, p_round)

  # work out how much space each plot needs to take up
  prop_width <- c(
    df_widths |>
      dplyr::filter_out(question %in% c("Neutral")) |>
      dplyr::summarise(
        min = min(p_round, na.rm = TRUE),
        max = max(p_round, na.rm = TRUE),
        width = max - min
      ) |>
      dplyr::pull(width),
    df_widths |>
      dplyr::filter(question %in% c("Neutral")) |>
      dplyr::summarise(
        min = min(p_round, na.rm = TRUE),
        max = max(p_round, na.rm = TRUE),
        width = max - min
      ) |>
      dplyr::pull(width)
  )

  # prepare the patchwork return object
  p_return <-
    patchwork::wrap_plots(
      p_main,
      p_neutral,
      widths = prop_width
      # axes = "collect_y"
    ) +
    # patchwork::plot_layout(widths = prop_width) +
    patchwork::plot_annotation(
      title = str_title |> stringr::str_wrap(width = 110),
      subtitle = str_subtitle |> stringr::str_wrap(width = 120),
      caption = str_caption,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(
          size = 20,
          family = "sans",
          face = "bold",
          margin = ggplot2::margin(t = 2, b = 2, unit = "mm")
        ),
        plot.subtitle = ggplot2::element_text(
          size = 18,
          family = "sans",
          margin = ggplot2::margin(b = 2, unit = "mm")
        ),
        plot.caption = ggplot2::element_text(
          size = 16,
          family = "sans",
          margin = ggplot2::margin(b = 2, unit = "mm")
        )
      )
    )

  # return the results
  return(list(
    df = df_summary,
    df_main = df_main,
    df_neutral = df_neutral,
    plot = p_return,
    plot_main = p_main,
    plot_neutral = p_neutral
  ))
}


#' Create a waffle plot of survey responses
#'
#' @description
#' Visualises Likert-scale survey responses as a waffle plot, grouping responses into Disagree, Neutral and Agree categories. Optionally highlights a particular question or response category with other responses displayed in subdued colours.
#'
#' @param df_summary A summarised data frame produced by `summarise_by_question()` containing survey responses
#' @param focus_question Optional question wording to highlight. Defaults to `NULL`, highlighting all questions
#' @param focus_response Optional response category to highlight: `"Disagree"`, `"Neutral"`, or `"Agree"`. Defaults to `NULL`
#' @param colour_palette_control Character vector of three colours for Disagree, Neutral and Agree, respectively
#' @param colour_subtle_ratio Amount by which non-focused colours are lightened, between 0 and 1
#' @param people_in_row Number of person icons representing 100% of responses. Defaults to 20.
#' @param person_size Size of the person icons. Defaults to 15
#' @param str_title Optional plot title
#' @param str_subtitle Optional plot subtitle
#' @param str_caption Optional plot caption
#'
#' @returns A named list containing:
#' - `plot` The resulting ggplot chart
#' - `df_waffle` Data used to construct the waffle plot
#' - `df_labels` Data used for response-focused labels
#' - `df_labels_question` Data used for question-focused labels
q04_waffle_plot <- function(
  df_summary,
  focus_question = NULL,
  focus_response = NULL,
  colour_palette_control = c("#f39c12", "#bdc3c7", "#3498db"),
  colour_subtle_ratio = 0.9,
  people_in_row = 20,
  person_size = 15,
  str_title = NULL,
  str_subtitle = NULL,
  str_caption = NULL
) {
  # define the subdued colour palette
  col_dis_subdued <- colorspace::lighten(
    "#f39c12",
    amount = colour_subtle_ratio
  )
  col_agr_subdued <- colorspace::lighten(
    "#3498db",
    amount = colour_subtle_ratio
  )
  col_neu_subdued <- colorspace::lighten(
    "#bdc3c7",
    amount = colour_subtle_ratio
  )

  # define the colour palette
  colour_palette <- c(
    "Disagree" = colour_palette_control[1],
    "Neutral" = colour_palette_control[2],
    "Agree" = colour_palette_control[3],
    "Disagree_bg" = col_dis_subdued,
    "Neutral_bg" = col_neu_subdued,
    "Agree_bg" = col_agr_subdued,
    "label" = "black"
  )

  # summarise data for the waffle plot
  df_waffle <-
    df_summary_overall |>
    # condense groups to simpler groupings
    dplyr::mutate(
      group = forcats::fct_collapse(
        .f = question,
        "Disagree" = c("Disagree", "Strongly disagree"),
        "Neutral" = c("Neutral"),
        "Agree" = c("Strongly agree", "Agree")
      )
    ) |>
    dplyr::summarise(
      p = sum(p, na.rm = TRUE),
      n = sum(n, na.rm = TRUE),
      .by = c(group, col, question_wording)
    ) |>
    # order questions in descending order of 'Agree' responses
    dplyr::mutate(
      p_agree = sum(p[group == "Agree"], na.rm = TRUE),
      .by = question_wording
    ) |>
    dplyr::mutate(
      question_wording = question_wording |>
        forcats::fct_infreq(w = p_agree) |>
        forcats::fct_rev()
    ) |>
    # uncount to expand the p values into individual rows for plotting
    # dplyr::summarise(
    #   p = sum(p, na.rm = TRUE),
    #   .by = c(question_wording, group)
    # ) |>
    tidyr::uncount(weights = round(p * people_in_row, digits = 0)) |>
    dplyr::mutate(x = dplyr::row_number(), .by = question_wording) |>
    # change colours depending on focus
    dplyr::mutate(
      # decide if the question is the focus
      foc_question = if (!is.null(focus_question)) {
        question_wording == focus_question
      } else {
        TRUE
      },
      # decide if the response is the focus
      foc_response = if (!is.null(focus_response)) {
        group == focus_response
      } else {
        TRUE
      },
      # combine to a colour
      colour = dplyr::case_when(
        foc_question & foc_response ~ as.character(group),
        .default = glue::glue("{group}_bg")
      ) |>
        forcats::fct(c(
          "Disagree",
          "Disagree_bg",
          "Neutral",
          "Neutral_bg",
          "Agree",
          "Agree_bg",
          "label"
        ))
    )

  # summarise data for labels where a type of response is in focus
  df_waffle_labels <-
    df_waffle |>
    # remove duplicates resulting from the uncount
    dplyr::select(-c(x, colour, p_agree)) |>
    dplyr::distinct() |>
    # calculate cumulative proportions for each group
    dplyr::mutate(
      cumul_p = cumsum(p),
      x_pos = dplyr::if_else(
        condition = group == "Agree",
        true = round(cumul_p * people_in_row, digits = 0) |> as.integer(),
        false = round(
          dplyr::lag(cumul_p, n = 1L) * people_in_row,
          digits = 0
        ) |>
          as.integer()
      ),
      .by = question_wording,
    ) |>
    # limit to the focal question
    dplyr::filter(group %in% c(focus_response)) |>
    # work out details needed for plotting
    dplyr::mutate(
      p_label = round(p * 100, digits = 1),
      n_label = nnhip_pretty_num(vec = n),
      c_label = dplyr::case_when(
        focus_response %in% c("Agree") ~ "Strongly agree / Agree",
        focus_response %in% c("Neutral") ~ "Neutral",
        focus_response %in% c("Disagree") ~ "Strongly disagree / Disagree"
      ),
      label = glue::glue("{c_label}\n{p_label}% ({n_label})"),
      colour = "label",
      .by = question_wording
    )

  # summarise data for labels where a question is in focus
  df_waffle_labels_question <-
    df_waffle |>
    # remove duplicates resulting from the uncount
    dplyr::select(-c(x, colour, p_agree)) |>
    dplyr::distinct() |>
    # limit to the focal question
    dplyr::filter(foc_question) |>
    # work out details needed for plotting
    dplyr::arrange(group) |>
    dplyr::mutate(
      x_cumul = cumsum(p),
      x_cumul_prev = dplyr::lag(x_cumul, n = 1L) |> dplyr::coalesce(0),
      x_pos = ((p / 2) + x_cumul_prev) * people_in_row,
      p_label = round(p * 100, digits = 1),
      n_label = nnhip_pretty_num(vec = n),
      c_label = dplyr::case_when(
        group %in% c("Agree") ~ "Strongly agree / Agree",
        group %in% c("Neutral") ~ "Neutral",
        group %in% c("Disagree") ~ "Strongly disagree / Disagree"
      ),
      label = glue::glue("{p_label}%\n({n_label})"),
      colour = "label",
    )

  # plot ---
  # load the fontawesome font for the waffle plot
  emojifont::load.fontawesome()

  # produce the main plot
  p <- df_waffle |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(y = question_wording, x = x, colour = colour)
    ) +
    ggplot2::geom_text(
      mapping = ggplot2::aes(label = emojifont::fontawesome("fa-user")),
      family = "fontawesome-webfont",
      size = person_size
    ) +
    ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
    ggplot2::scale_colour_manual(values = colour_palette) +
    ggplot2::theme(
      legend.position = "none",
      plot.title.position = "plot",
      axis.title = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      title = str_title |> stringr::str_wrap(width = 120),
      subtitle = str_subtitle |> stringr::str_wrap(width = 120),
      caption = str_caption
    )

  # add in the labels if requested
  if (is.null(focus_question) && !is.null(focus_response)) {
    # decide which side to justify the label
    if (focus_response == "Agree") {
      hjust <- 0
      nudge_x <- 0.5
    } else {
      hjust <- 1
      nudge_x <- 0
    }

    # update the plot
    p <- p +
      ggplot2::geom_label(
        data = df_waffle_labels,
        mapping = ggplot2::aes(x = x_pos, label = label),
        size = 5,
        linewidth = 0.2,
        hjust = hjust,
        nudge_x = nudge_x
      )
  }

  if (!is.null(focus_question) && is.null(focus_response)) {
    # add labels for each response category for
    p <- p +
      ggplot2::geom_label(
        data = df_waffle_labels_question,
        mapping = ggplot2::aes(x = x_pos, label = label),
        size = 5,
        linewidth = 0,
        hjust = 0,
        nudge_y = 0.4
      )
  }

  # return the result
  return(list(
    plot = p,
    df_waffle = df_waffle,
    df_labels = df_waffle_labels,
    df_labels_question = df_waffle_labels_question
  ))
}


#' Produce adjusted and unadjusted outcome comparisons
#'
#' @description
#' Co-ordinates survey data preparation, model fitting and marginal comparisons for a given outcome.
#'
#' @param df A respondent-level data frame containing survey responses, predictors and survey weights
#' @param outcome Character giving the name of the outcome variable to calculate for. One of either `outcome1_knowledge`, `outcome2_lookafter`, `outcome3_help`, `outcome4_involved`.
#'
#' @returns A tibble containing ajusted and unadjusted percentage-point differences, confidence intervals and reference categories for each predictor.
#'
#' @seealso [q04_model_prepare_data()], [q04_model_produce_models()], [q04_model_get_adjusted_unadjusted()]
q04_model <- function(df, outcome = NULL, str_title = NULL) {
  # validate parameters
  match.arg(
    arg = outcome,
    choices = c(
      "outcome1_knowledge",
      "outcome2_lookafter",
      "outcome3_help",
      "outcome4_involved"
    ),
    several.ok = FALSE
  )

  # define the title
  if (is.null(str_title)) {
    str_title <- "Health confidence: **{outcome}**"
  }

  # define the predictors
  predictors <- c(
    "age" = "Age group",
    "sex" = "Sex",
    "aboutyou_ethnicity_cat" = "Broad ethnic group",
    "imd_quintile" = "Deprivation quintile",
    "aboutyou_ltc" = "Long-term condition",
    "frailty" = "HFRS frailty category",
    "patient_unpaidcarer" = "Unpaid carer",
    "patient_coordinator" = "Named care co-ordinator"
  )

  # get a clean, prepared survey model
  srvy_model <- q04_model_prepare_data(
    df = df,
    predictors = predictors,
    outcome = outcome
  )

  # get a set of glm models for this outcome:predictor set
  list_models <- q04_model_produce_models(
    srvy_model = srvy_model,
    outcome_var = outcome,
    predictors = predictors |> names()
  )

  # loop through the predictors and get the adjusted and unadjusted figures
  df_rtn <- purrr::map(
    .x = predictors |> names(),
    .progress = "Getting un/adjusted figures",
    .f = \(.x) {
      # prepare a string representation of the model name
      model <- glue::glue("mod_{.x}") |> as.character()

      # get the un/adjusted figures
      q04_model_get_adjusted_unadjusted(
        mod_unadjusted = list_models[[model]],
        mod_full = list_models[["mod_full"]],
        var = .x
      )
    }
  ) |>
    dplyr::bind_rows() |>
    # add a more descriptive term to the resulting dataset for plotting
    # falling back on `term` if no description is available
    dplyr::mutate(
      avg_effect = mean(abs(estimate), na.rm = TRUE),
      max_effect = max(abs(estimate), na.rm = TRUE),
      term_description = predictors[term] |> unname() |> dplyr::coalesce(term),
      .by = term
    ) |>
    # order terms in descending order of estimate
    dplyr::mutate(
      term_description = term_description |>
        forcats::fct_reorder(.x = abs(avg_effect), .desc = TRUE)
      # forcats::fct_reorder(.x = abs(max_effect), .desc = TRUE)
    )

  # plotting
  # get the forest plot
  p_forest <- q04_model_forestplot(df_results = df_rtn, str_title = str_title)

  # get the dumbbell plot
  p_dumbbell <- q04_model_dumbbellplot(
    df_results = df_rtn,
    str_title = str_title,
    plot_ci = TRUE,
    plot_adjusted = TRUE,
    symmetric_xaxis = TRUE
  )

  # return
  return(list(
    df = df_rtn,
    list_models = list_models,
    plot_forest = p_forest,
    plot_dumbbell = p_dumbbell
  ))
}

#' Prepare data for health confidence survey-weighted modelling
#'
#' @description
#' Creates binary agreement outcomes for the four health confidence questions, prepares categorical predictors and constructs a weighted survey design.
#'
#' @param df A respondent-level data frame containing survey responses, predictors and survey weights.
#' @param predictors Character vector identifying predictor variables required for modelling.
#'
#' @returns A survey design object created using [srvyr::as_survey_design()], restricted to respondents with complete required data.
q04_model_prepare_data <- function(df, predictors, outcome) {
  # define outcome categories
  outcome_agree <- c("Strongly agree", "Agree")
  outcome_notagree <- c("Neutral", "Disagree", "Strongly disagree")

  # 1. calculate the outcome variables and sort out the factor ordering of predictors
  df_model_prep <- df |>
    dplyr::mutate(
      # OUTCOMES ----
      # outcome: I know enough about my health
      outcome1_knowledge = dplyr::case_when(
        patient_healthconfsc_1 %in% outcome_agree ~ 1,
        patient_healthconfsc_1 %in% outcome_notagree ~ 0,
        .default = NA_real_
      ),

      # outcome: I can look after my health
      outcome2_lookafter = dplyr::case_when(
        patient_healthconfsc_2 %in% outcome_agree ~ 1,
        patient_healthconfsc_2 %in% outcome_notagree ~ 0,
        .default = NA_real_
      ),

      # outcome: I can get the right help if I need it
      outcome3_help = dplyr::case_when(
        patient_healthconfsc_3 %in% outcome_agree ~ 1,
        patient_healthconfsc_3 %in% outcome_notagree ~ 0,
        .default = NA_real_
      ),

      # outcome: I am involved in decisions about me
      outcome4_involved = dplyr::case_when(
        patient_healthconfsc_4 %in% outcome_agree ~ 1,
        patient_healthconfsc_4 %in% outcome_notagree ~ 0,
        .default = NA_real_
      ),

      # PREDICTORS ---
      # age (ordinal)
      age = forcats::fct_collapse(
        .f = age,
        "18 to 34" = c("18 to 24", "25 to 34"),
        "35 to 54" = c("35 to 44", "45 to 54"),
        "55 to 74" = c("55 to 64", "65 to 74"),
        "75+" = c("75 to 84", "85+")
      ),

      # sex (freq, drop 'I would prefer not to say' n = 18)
      sex = sex |>
        forcats::fct_na_level_to_value(
          extra_levels = c("I would prefer not to say")
        ) |>
        forcats::fct_infreq(),

      # ethnicity (freq)
      aboutyou_ethnicity_cat = aboutyou_ethnicity_cat |> forcats::fct_infreq(),

      # deprivation (ordinal, reversed order)
      imd_quintile = imd_quintile |>
        as.character() |>
        forcats::fct(levels = c("1", "2", "3", "4", "5")) |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("Quintile {.x}")
        }) |>
        forcats::fct_rev(),

      # long-term condition ('No' first)
      aboutyou_ltc = aboutyou_ltc |> forcats::fct_relevel("No"),

      # frailty ('Intermediate' first)
      frailty = frailty |> forcats::fct_relevel("Intermediate"),

      # unpaid carer ('No' first)
      patient_unpaidcarer = patient_unpaidcarer |> forcats::fct_relevel("No"),

      # patient co-ordinator ('No' first)
      patient_coordinator = patient_coordinator |> forcats::fct_relevel("No")
    )

  # checking factor conversions
  # df_model_prep |> dplyr::count(patient_unpaidcarer)

  # convert to a {survey} object
  srvy_model <-
    df_model_prep |>
    srvyr::as_survey_design(weights = weight) |>
    # drop responses where there are missing details in the outcome or any of the predictor variables
    srvyr::drop_na(dplyr::any_of(c(outcome, predictors)))

  return(srvy_model)
}

#' Fit survey-weighted health confidence regression models
#'
#' @description
#' Fits a fully-adjusted quasibinomial regression model and separate unadjusted models for each specified predictor.
#'
#' @param srvy_model A survey design object containing the modelling data
#' @param outcome_var Character scalar identifying the binary outcome
#' @param predictors Character vector of predictor variable names
#'
#' @returns A named list of survey-weighted GLM objects, containing `mod_full` and one `mod_<predictor>` model per predictor.
q04_model_produce_models <- function(
  srvy_model,
  outcome_var,
  predictors
) {
  # produce a fully-adjusted model
  formula_obj <- stats::reformulate(
    termlabels = predictors,
    response = outcome_var
  )
  mod_full <- survey::svyglm(
    design = srvy_model,
    formula = formula_obj,
    family = stats::quasibinomial()
  )

  # iterate over each predictor variable and produce a list of models
  models_single <- purrr::map(
    .x = predictors,
    .progress = "Generating models",
    .f = \(.x) {
      # create a formula
      formula_obj <- stats::reformulate(
        termlabels = .x,
        response = outcome_var
      )

      # create the model
      model <- survey::svyglm(
        design = srvy_model,
        formula = formula_obj,
        family = stats::quasibinomial()
      )
    }
  )

  # name the models
  rtn_models <- stats::setNames(
    object = models_single,
    nm = glue::glue("mod_{predictors}")
  )
  # add in the full model
  rtn_models[["mod_full"]] <- mod_full

  # add in srvyr object and formula too (debugging)
  rtn_models[["srvy_model"]] <- srvy_model
  rtn_models[["formula_obj"]] <- formula_obj

  # return
  return(rtn_models)
}

#' Calculate survey-weighted marginal probability differences
#'
#' @description
#' Uses marginal standardisation to estimate average differences in predicted agreement probabilities, expressed in percentage points.
#'
#' @param model A fitted survey-weighted GLM
#' @param model_name Character label identifying the model
#' @param vars Named list specifying variables and comparison types for [marginleffects::avg_comparisons()].
#'
#' @returns A tibble containing marginal comparisons, standard errors, confidence intervals and percentage-point estimates.
q04_model_get_comparison <- function(
  model = NULL,
  model_name = NULL,
  vars = NULL
) {
  # extract the model weights
  w <- model$survey.design$variables$weight

  # confirm the weights is the expected length
  stopifnot(length(w) == nrow(stats::model.frame(model)))

  # get a dataframe showing average comparison
  df_rtn <-
    marginaleffects::avg_comparisons(
      model = model,
      variables = vars,
      type = "response",
      wts = w
    ) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      model = model_name,
      estimate_pp = estimate * 100,
      conf_low_pp = conf.low * 100,
      conf_high_pp = conf.high * 100
    )

  # return the result
  return(df_rtn)
}

#' Compare adjusted and unadjusted health confidence associations
#'
#' @description
#' Calculates marginal probability differences relative to a predictor's reference category using unadjusted and fully adjusted models. Adds reference rows and prepares factor ordering for plotting.
#'
#' @param mod_unadjusted A survey-weighted GLM containing the predictor
#' @param mod_full A fully adjusted survey-weighted GLM
#' @param var Character scalar identifying the predictor to compare
#'
#' @returns A tibble containing adjusted and unadjusted percentage-point differences, confidence intervals, labels and reference categories.
q04_model_get_adjusted_unadjusted <- function(
  mod_unadjusted,
  mod_full,
  var = NULL
) {
  # validate input
  stopifnot(!is.null(var))

  # create a list indicating that we would like the comparison for var to be
  # based on the reference level
  vars_list <- setNames(object = list("reference"), nm = var)

  # get a tibble showing adjusted and unadjusted pp differences
  df_differences <- dplyr::bind_rows(
    # unadjusted differences
    q04_model_get_comparison(
      model = mod_unadjusted,
      model_name = "Unadjusted",
      vars = vars_list
    ),

    # fully adjusted differences
    q04_model_get_comparison(
      model = mod_full,
      model_name = "Adjusted",
      vars = vars_list
    )
  )

  # tidy up the tibble
  df_diff_tidy <-
    df_differences |>
    # separate `contrast` column into `level` and `reference` cols
    tidyr::separate_wider_delim(
      cols = contrast,
      delim = " - ",
      names = c("level", "reference")
    ) |>
    dplyr::mutate(
      # sort the model by unadjusted to fully adjusted
      model = model |>
        forcats::fct(levels = c("Unadjusted", "Adjusted")) |>
        forcats::fct_rev(),

      # create a label for showing the point and 95% CI
      label_est = prettyunits::pretty_round(x = estimate_pp, digits = 1),
      label_lo = prettyunits::pretty_round(x = conf_low_pp, digits = 1),
      label_hi = prettyunits::pretty_round(x = conf_high_pp, digits = 1),
      label = glue::glue("{label_est} ({label_lo},{label_hi})")
    )

  # extract the reference value from the tibble as character
  ref_val <- df_diff_tidy |> dplyr::distinct(reference) |> dplyr::pull()

  # add the reference level as two new rows for plotting on the zero line
  df_tidy <- dplyr::bind_rows(
    df_diff_tidy,
    df_diff_tidy |>
      dplyr::distinct(term, reference, model) |>
      dplyr::mutate(
        level = reference,
        # set values at zero for visual indication of reference
        estimate_pp = 0,
        conf_low_pp = 0,
        conf_high_pp = 0
      )
  ) |>
    dplyr::mutate(
      # reconvert level to a factor, the same as the source model's data
      level = level |>
        forcats::fct(levels = mod_full$data[[var]] |> levels()) |>
        forcats::fct_relabel(.fun = \(.x) {
          dplyr::case_when(
            .x == ref_val ~ glue::glue("(ref) {.x}"),
            .default = .x
          )
        }) |>
        forcats::fct_rev()
    ) |>
    # sort for better scanning
    dplyr::arrange(level, model)

  # return the tidied data
  return(df_tidy)
}

#' Plot health confidence model estimates as a forest plot
#'
#' @description
#' Creates a faceted forest plot comparing unadjusted and adjusted percentage-point differences in agreement relative to reference groups. Displays point estimates, 95% confidence intervals and reference categories, with optional estimate labels.
#'
#' @param df_results A data frame containing model results, including `term_description`, `term`, `level`, `model`, `estimate`, `estimate_pp`, `conf_low_pp`, `conf_high_pp` and if `plot_labels = TRUE`, `label`.
#' @param colour_palette A named character vector specifying colours for each model. Defaults to yellow for unadjusted and green for adjusted.
#' @param plot_labels Logical; whether to display estimate labels
#' @param str_title, Optional character string for the plot title
#' @param str_subtitle Optional character string for the plot subtitle
#' @param str_caption Optional character string for the plot caption
#'
#' @returns A `ggplot` object
q04_model_forestplot <- function(
  df_results,
  colour_palette = c("Unadjusted" = "#f1c40f", "Adjusted" = "#2ecc71"),
  plot_labels = FALSE,
  str_title = NULL,
  str_subtitle = NULL,
  str_caption = NULL
) {
  # construct the titles
  if (is.null(str_title)) {
    str_title <- "Health confidence"
  }

  if (is.null(str_subtitle)) {
    # str_subtitle <- "<span style='color:#f1c40f;'>**Unadjusted**</span> and <span style='color:#2ecc71;'>**adjusted**</span> percentage-point differences in agreement, relative to each reference group"
    str_subtitle <- glue::glue(
      "<span style='color:{colour_palette['Unadjusted']};'>**Unadjusted**</span> and <span style='color:{colour_palette['Adjusted']};'>**adjusted**</span> percentage-point differences in agreement, relative to each reference group"
    )
  }

  if (is.null(str_caption)) {
    str_caption <- "Points show differences in the proportion agreeing or strongly agreeing that they know enough about their health.<br>Horizontal lines indicate 95% confidence intervals. Adjusted estimates account for age, sex, ethnicity, deprivation, long-term conditions, frailty, unpaid carer status and<br>named care co-ordinator status. Results are survey-weighted and describe associations rather than causal effects."
  }

  # ensure the variable which is used for faceting is string-wrapped
  df_results <-
    df_results |>
    # word-wrap `term_description` whilst keeping the factor
    dplyr::mutate(
      term_description = term_description |>
        forcats::fct_relabel(.fun = \(.x) {
          stringr::str_wrap(string = .x, width = 15)
        })
    )

  # construct the plot
  p <-
    df_results |>
    ggplot2::ggplot(mapping = ggplot2::aes(y = level)) +
    # vertical zero line
    ggplot2::geom_vline(xintercept = 0, colour = "#2c2825", linewidth = 0.5) +

    # point range estimates
    ggplot2::geom_pointrange(
      data = df_results |> dplyr::filter(!is.na(estimate)),
      mapping = ggplot2::aes(
        y = level,
        x = estimate_pp,
        xmin = conf_low_pp,
        xmax = conf_high_pp,
        colour = model
      ),
      position = ggplot2::position_dodge(width = 0.5),
      size = 1,
      linewidth = 2,
      lineend = "round"
    ) +

    # add a horizontal line indicating reference points
    ggplot2::geom_hline(
      data = df_results |>
        dplyr::filter(is.na(estimate)) |>
        dplyr::distinct(term_description, term, level, reference, estimate_pp),
      mapping = ggplot2::aes(yintercept = level),
      linewidth = 0.2,
      linetype = "dotted"
    ) +

    # add in reference points and subdued black points
    ggplot2::geom_point(
      data = df_results |>
        dplyr::filter(is.na(estimate)) |>
        dplyr::distinct(term_description, term, level, reference, estimate_pp),
      mapping = ggplot2::aes(y = level, x = estimate_pp),
      size = 2,
      colour = "#686f73"
    ) +

    # scales
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(add = c(4))
    ) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.75)) +
    ggplot2::labs(
      x = "Difference in agreement (percentage points)",
      y = NULL,
      title = str_title,
      subtitle = str_subtitle,
      caption = str_caption
    ) +
    ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(linewidth = 0.4),

      # titles
      plot.title = ggtext::element_markdown(),
      plot.title.position = "plot",
      plot.subtitle = ggtext::element_markdown(),
      plot.caption.position = "plot",
      # plot.caption = ggplot2::element_text(hjust = 0),
      plot.caption = ggtext::element_markdown(hjust = 0),
      legend.position = "none",

      # facets
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(
        angle = 0,
        vjust = 1,
        face = "bold",
        hjust = 0
      ),
      panel.spacing = ggplot2::unit(0, "pt")
    ) +
    ggplot2::scale_colour_manual(values = colour_palette) +
    ggplot2::facet_grid(
      rows = ggplot2::vars(term_description),
      switch = "y",
      scales = "free_y",
      space = "free"
    )

  # add data labels if requested
  if (plot_labels) {
    p <- p +
      ggplot2::geom_label(
        data = df_results |> tidyr::drop_na(estimate),
        mapping = ggplot2::aes(
          y = level,
          x = conf_high_pp + 0.5,
          label = label
        ),
        position = ggplot2::position_dodge(width = 0.5),
        size = 5,
        hjust = 0,
        linewidth = 0,
        colour = "black"
      )
  }

  # return
  return(p)
}


#' Plot differences in health confidence by population characteristics
#'
#' @description
#' Creates a faceted dumbbell plot showing survey-weighted percentage point differences in health confidence relative to reference categories. Supports progressive presentation of unadjusted and adjusted estimates, confidence intervals and numerical labels for scrollytelling.
#'
#' @param df_results A data frame containing model results, including `term_description`, `term`, `level`, `model`, `estimate`, `estimate_pp`, `conf_low_pp`, `conf_high_pp`, and `reference`, as produced by [q04_model()].
#' @param colour_palette Named character vector specifying colours for `"Unadjusted"` and `"Adjusted"` estimates.
#' @param plot_labels Logical. Whether to display numerical labels showing the absolute magnitude of the estimates for each category. Defaults to `FALSE`.
#' @param str_title Optional character string specifying the plot title.
#' @param str_subtitle Optional character string specifying the plot subtitle.
#' @param str_caption Optional character string specifying the plot caption.
#' @param symmetric_xaxis Logical. Whether to use a symmetric x-axis centred on zero, with limits derived from the confidence intervals and rounded upwards to the nearest five percentage points. Defaults to `FALSE`.
#' @param x_axis_range Optional numeric vector of length two specifying the x-axis limits. Ignored when `symmetric_xaxes = TRUE`. Default to NULL.
#' @param plot_adjusted Logical. Whether to display both adjusted and unadjusted estimates, connected by lines. When `FALSE`, only unadjusted estimates are shown. Defaults to `FALSE`.
#' @param plot_ci Logical. Whether to display 95% confidence intervals around the estimates. Defaults to `FALSE`.
#'
#' @details
#' Reference categories are indicated by grey points and dotted horizontal lines. Adjusted estimates account for demographic, socioeconomic and health-related characteristics. Estimates describe associations rather than causal effects.
#'
#' @returns A `ggplot` object
q04_model_dumbbellplot <- function(
  df_results,
  colour_palette = c(Unadjusted = "#7A8793", Adjusted = "#0072B2"),
  plot_labels = FALSE,
  str_title = NULL,
  str_subtitle = NULL,
  str_caption = NULL,
  symmetric_xaxis = FALSE,
  x_axis_range = NULL,
  plot_adjusted = FALSE,
  plot_ci = FALSE
) {
  # construct the titles
  if (is.null(str_title)) {
    str_title <- "Health confidence"
  }

  if (is.null(str_subtitle) & plot_adjusted) {
    str_subtitle <- glue::glue(
      "<span style='color:{colour_palette['Unadjusted']};'>**Unadjusted**</span> and <span style='color:{colour_palette['Adjusted']};'>**adjusted**</span> percentage-point differences in agreement, relative to each reference group"
    )
  }

  if (is.null(str_subtitle) & !plot_adjusted) {
    str_subtitle <- glue::glue(
      "<span style='color:{colour_palette['Unadjusted']};'>**Unadjusted**</span> percentage-point differences in agreement, relative to each reference group"
    )
  }

  if (is.null(str_caption)) {
    # str_caption <- "**Reading the chart:** Points show percentage-point differences in the proportion agreeing or strongly agreeing. Horizontal lines show 95% confidence intervals.<br>
    #   **Adjustment:** Adjusted estimates account for age, sex, ethnicity, deprivation, long-term conditions, frailty, unpaid carer status and named care co-ordinator status.<br>
    #   Estimates are survey-weighted and describe associations rather than causal effects."

    # base text
    str_caption <- "**Reading the chart:** Points show percentage-point differences in the proportion agreeing or strongly agreeing."

    # add in details for confidence intervals
    if (plot_ci) {
      str_caption <- paste(
        str_caption,
        "Horizontal lines show 95% confidence intervals.<br>"
      )
    } else {
      str_caption <- paste(str_caption, "<br>")
    }

    # add in details for adjusted points
    if (plot_adjusted) {
      str_caption <- paste(
        str_caption,
        "**Adjustment:** Adjusted estimates account for age, sex, ethnicity, deprivation, long-term conditions, frailty, unpaid carer status and named care co-ordinator status.<br>"
      )
    }

    # add the caution to all versions
    str_caption <- paste(
      str_caption,
      "Estimates are survey-weighted and describe associations rather than causal effects."
    )
  }

  # focus on unadjusted if requested
  if (!plot_adjusted) {
    df_results <- df_results |> dplyr::filter(model == "Unadjusted")
  }

  # ensure the variable which is used for faceting is string-wrapped
  df_results <-
    df_results |>
    # word-wrap `term_description` whilst keeping the factor
    dplyr::mutate(
      term_description = term_description |>
        forcats::fct_relabel(.fun = \(.x) {
          stringr::str_wrap(string = .x, width = 15)
        })
    )

  # prepare the data for the labels
  df_labels <-
    df_results |>
    dplyr::filter(!is.na(estimate)) |>
    dplyr::summarise(
      # left-side labels
      left_text = min(estimate_pp, na.rm = TRUE) |>
        abs() |>
        round(digits = 0) |>
        as.integer(),
      left_x = min(conf_low_pp, na.rm = TRUE),

      # right-hand side labels
      right_text = max(estimate_pp, na.rm = TRUE) |>
        abs() |>
        round(digits = 0) |>
        as.integer(),
      right_x = max(conf_high_pp, na.rm = TRUE),
      .by = c(term_description, term, level)
    )

  # construct the plot
  p <-
    df_results |>
    ggplot2::ggplot(mapping = ggplot2::aes(y = level)) +

    # vertical zero line
    ggplot2::geom_vline(xintercept = 0, colour = "#2c2825", linewidth = 0.3)

  # add the bar connecting unadjusted with adjusted points (if requested)
  if (plot_adjusted) {
    p <- p +
      # add the bar connecting the points
      ggplot2::geom_line(
        mapping = ggplot2::aes(x = estimate_pp, y = level),
        linewidth = 3,
        alpha = 0.05
      )
  }

  # add error bars (if requested)
  if (plot_ci) {
    p <- p +
      # add faint error bars to the points
      ggplot2::geom_errorbar(
        mapping = ggplot2::aes(
          y = level,
          xmin = conf_low_pp,
          xmax = conf_high_pp,
          colour = model
        ),
        orientation = "y",
        linewidth = 0.2,
        width = 0.2
      )
  }

  # continue with plot construction
  p <- p +

    # add the dumbbell points
    ggplot2::geom_point(
      data = df_results |> dplyr::filter(!is.na(estimate)),
      mapping = ggplot2::aes(
        x = estimate_pp,
        y = level,
        colour = model,
        size = model
      )
    ) +

    # add a horizontal line indicating reference points
    ggplot2::geom_hline(
      data = df_results |>
        dplyr::filter(is.na(estimate)) |>
        dplyr::distinct(term_description, term, level, reference, estimate_pp),
      mapping = ggplot2::aes(yintercept = level),
      linewidth = 0.2,
      linetype = "dotted"
    ) +

    # add in reference points and subdued black points
    ggplot2::geom_point(
      data = df_results |>
        dplyr::filter(is.na(estimate)) |>
        dplyr::distinct(term_description, term, level, reference, estimate_pp),
      mapping = ggplot2::aes(y = level, x = estimate_pp),
      size = 2,
      colour = "#686f73"
    ) +

    # scales
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.75)) +
    # labels
    ggplot2::labs(
      x = "Difference in agreement (percentage points)",
      y = NULL,
      title = str_title,
      subtitle = str_subtitle,
      caption = str_caption
    ) +
    # theme
    ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(linewidth = 0.2),

      # titles
      plot.title = ggtext::element_markdown(),
      plot.title.position = "plot",
      plot.subtitle = ggtext::element_markdown(),
      plot.caption.position = "plot",
      plot.caption = ggtext::element_markdown(
        hjust = 0,
        size = 13,
        lineheight = 1.5,
        padding = ggplot2::unit(c(5, 0, 0, 0), units = "pt")
      ),
      legend.position = "none",

      # facets
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(
        angle = 0,
        vjust = 1,
        face = "bold",
        hjust = 0
      ),
      panel.spacing = ggplot2::unit(0, "pt")
    ) +
    ggplot2::scale_colour_manual(values = colour_palette) +
    ggplot2::scale_size_manual(
      values = c("Unadjusted" = 2.5, "Adjusted" = 3.5)
    ) +
    ggplot2::facet_grid(
      rows = ggplot2::vars(term_description),
      switch = "y",
      scales = "free_y",
      space = "free"
    )

  # make symmetrical x-axis if requested
  if (symmetric_xaxis) {
    # work out the absolute range
    max_abs <- max(
      abs(c(df_results$conf_low_pp, df_results$conf_high_pp)),
      na.rm = TRUE
    )
    x_limit <- ceiling(max_abs / 5) * 5

    p <- p +
      ggplot2::scale_x_continuous(limits = c(-x_limit, x_limit))
  }

  # manually define the x-axis range if requested
  if (!symmetric_xaxis & !is.null(x_axis_range)) {
    p <- p +
      ggplot2::scale_x_continuous(limits = x_axis_range)
  }

  # add plot labels if requested
  if (plot_labels) {
    p <- p +
      # add LEFT-side labels
      ggplot2::geom_label(
        data = df_labels,
        mapping = ggplot2::aes(y = level, x = left_x, label = left_text),
        nudge_x = -1,
        size = 4,
        linewidth = 0,
        fontface = "bold",
        alpha = 0.2
      ) +

      # add RIGHT-side labels
      ggplot2::geom_label(
        data = df_labels,
        mapping = ggplot2::aes(y = level, x = right_x, label = right_text),
        nudge_x = 1,
        size = 4,
        linewidth = 0,
        fontface = "bold",
        alpha = 0.2
      )
  }

  # return
  return(p)
}

q04_model_check_assumptions <- function(
  model,
  threshold = 2,
  interactions = NULL
) {
  cli::cli_progress_message("Checking multicolinearity")
  multicollinearity <- q04_model_check_assumption_multicollinearity(
    model = model,
    threshold = threshold
  )

  cli::cli_progress_message("Checking separation")
  separation <- q04_model_check_assumption_separation(
    srvy_model = model$survey.design,
    formula = stats::formula(model)
  )

  cli::cli_progress_message("Checking calibration")
  calibration <- q04_model_check_assumption_calibration(model = model)

  cli::cli_progress_message("Checking sensitivity")
  if (is.null(interactions)) {
    interactions <- c(
      "frailty:patient_unpaidcarer",
      "frailty:aboutyou_ltc",
      "frailty:patient_coordinator",
      "age:aboutyou_ltc"
    )
  }
  sensitivity <- q04_model_sensitivity(
    model = model,
    interactions = interactions
  )

  return(list(
    multicollinearity = multicollinearity,
    separation = separation,
    calibration = calibration,
    sensitivity = sensitivity,
    issues = any(
      multicollinearity$issues,
      separation$issues,
      calibration$issues,
      sensitivity$issues
    )
  ))
}

#' Check multicollinearity in a survey-weighted regression model
#'
#' @description
#' Calculates generalised variance inflation factors (GVIFs) and flags predictors whose adjusted GVIF exceeds a specified threshold
#'
#' @param model A fitted regression model, typically from [survey::svyglm()]
#' @param threshold Numeric threshold for the adjusted GVIF. Defaults to 2.
#'
#' @returns A list containing:
#' - `issues` Logical indicating whether any predictor exceeds the specified threshold
#' - `df_car` Tibble containing GVIF, degrees of freedom, adjusted GVIF and a flag for each predictor
#' @details
#' The adjusted GVIF is calculated as GVIF^(1/(2*Df)).
#' The threshold is a screening criterion rather than a formal statistical test of multicollinearity.
q04_model_check_assumption_multicollinearity <- function(model, threshold = 2) {
  # work out if any issues with predictors
  df_rtn <- model |>
    car::vif() |>
    tibble::as_tibble(rownames = "predictor") |>
    dplyr::rename(GVIF2 = `GVIF^(1/(2*Df))`)

  # capture the result
  bool_rtn <- any(df_rtn$GVIF2 >= 2)

  # alert the user
  if (any(df_rtn$GVIF2 >= 2)) {
    cli::cli_alert("Possible multicollinearity detected")
  } else {
    cli::cli_alert_success("No multicollinearity detected")
  }

  # return the result
  return(list(issues = bool_rtn, df_car = df_rtn))
}


#' Check for separation in a survey-weighted logistic regression model
#'
#' @description
#' Detects complete or quasi-complete separation using unique predictor-outcome combinations, reducing computational demands for large survey datasets.
#'
#' @param srvy_model A survey design object containing the modelling data, typically created using [srvyr::as_survey_design()].
#' @param formula A model formula specifying a binary outcome and its predictors.
#'
#' @returns A list containing:
#' - `issues` Logical indicating whether separation was detected
#' - `object` The result returned by [detectseparation::detect_separation()].
#'
#' @details
#' Duplicate predictor-outcome combinations are removed before constructing the model matrix. This preserves the separation constraints while reducing the number of observations examined.
#'
#' The diagnostic assesses separation in the underlying binomial regression model and does not incorporate complex survey design features into the separation test.
q04_model_check_assumption_separation <- function(
  srvy_model,
  formula
) {
  # extract variables from the model formula
  outcome <- all.vars(formula[[2]])
  predictors <- all.vars(stats::delete.response(stats::terms(formula)))

  # get survey data
  df_check <- srvy_model$variables

  # instead of presenting all 300k observations to {detectseparation}, which takes
  # a very long time to compute, find only unique combinations of predictors &
  # outcome and present this instead.

  # retain unique predictor-outcome combinations
  df_aggregate <- df_check |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c(predictors, outcome))))

  # construct a model matrix (x)
  x <- stats::model.matrix(object = formula, data = df_aggregate)

  # extract the binary outcome (y)
  y <- stats::model.frame(formula = formula, data = df_aggregate) |>
    stats::model.response()

  # check for separation issues
  result <- detectseparation::detect_separation(
    x = x,
    y = y,
    family = stats::binomial(),
    control = detectseparation::detect_separation_control(
      separation_type = TRUE
    )
  )

  # validate the result
  if (
    !is.logical(result$outcome) ||
      length(result$outcome) != 1L ||
      is.na(result$outcome)
  ) {
    cli::cli_abort("Separation detection returned an unexpected result")
  }

  bool_rtn <- isTRUE(result$outcome)

  # alert the user
  if (bool_rtn) {
    cli::cli_alert_danger("Complete or quasi-complete separation detected")
  } else {
    cli::cli_alert_success("No separation detected")
  }

  # return the result
  return(list(issues = result$outcome, object = result))
}

#' Screen survey-weighted logistic regression models for calibration issues
#'
#' @description
#' Compares observed and predicted outcome probabilities across deciles of predicted probability, both overall and within predictor subgroups. Flags potentially concerning discrepancies for further invesigation.
#'
#' @param model A fitted survey-weighted logistic regression model, typicaly produced using [survey::svyglm()].
#' @param n_groups Integer number of calibration groups. Defaults to 10.
#'
#' @returns A list containing:
#' - `issues` Logical indicating whether potential calibration issues were identified by the screening criteria.
#' - `df` Tibble containing observed and predicted probabilities, standard errors, sample sizes, differences and screening flags for each calibration group and predictor subgroup.
#' - `df_summary` Tibble summarising calibration by subgroup, including weighted mean absolute error, maximum absolute error, sparse-cell counts and screening flags.
#' - `plots` Named list of ggplot calibration plots, one for each predictor
#'
#' @details
#' Calibration is assessed using survey-weighted observed and predicted probabilities. Absolute discrepancies of 5 and 10 percentage points are flagged for investigation, while cells containing fewer than 100 observations are identified as sparse.
#'
#' These thresholds are pragmatic screening criteria, not formal tests of model adequacy. Calibration is assessed in-sample, flagged discrepancies should be investigated before drawing conclusions.
q04_model_check_assumption_calibration <- function(model, n_groups = 10) {
  # extract model data
  df_check <- model$survey.design$variables

  # extract outcome
  formula <- model$formula
  outcome <- all.vars(formula[[2]])
  predictors <- all.vars(stats::delete.response(stats::terms(formula)))

  # add fitted probabilities
  df_check <- df_check |>
    dplyr::mutate(predicted = stats::fitted(model) |> as.numeric())

  # validate alignment
  stopifnot(
    nrow(df_check) == length(stats::fitted(model))
  )

  # create calibration groups
  df_check <- df_check |>
    dplyr::mutate(
      calibration_group = dplyr::ntile(predicted, n_groups)
    )

  # preserve survey deisgn
  design_check <- model$survey.design
  design_check$variables <- df_check

  # ensure is a survey object
  design_check <- design_check |> srvyr::as_survey()

  # calculate calibration - overall
  df_calibration <- design_check |>
    srvyr::summarise(
      observed = srvyr::survey_mean(.data[[outcome]], na.rm = TRUE),
      predicted = srvyr::survey_mean(predicted, na.rm = TRUE),
      n = srvyr::unweighted(srvyr::n()),
      weighted_n = srvyr::survey_total(rep(1, srvyr::n()), vartype = NULL),
      .by = calibration_group
    ) |>
    dplyr::mutate(
      type = "calibration group",
      group = calibration_group |> as.character()
    )

  # calculate calibration - subgroup
  df_calibration_subgroup <- purrr::map(
    .x = predictors,
    .f = \(.x) {
      df <- design_check |>
        srvyr::summarise(
          observed = srvyr::survey_mean(.data[[outcome]], na.rm = TRUE),
          predicted = srvyr::survey_mean(predicted, na.rm = TRUE),
          n = srvyr::unweighted(srvyr::n()),
          weighted_n = srvyr::survey_total(rep(1, srvyr::n()), vartype = NULL),
          .by = c(.data[[.x]], calibration_group)
        ) |>
        dplyr::mutate(type = .x) |>
        dplyr::rename(group = dplyr::all_of(.x)) |>
        dplyr::mutate(group = as.character(group))
    }
  ) |>
    dplyr::bind_rows()

  # work out differences
  df_rtn <- dplyr::bind_rows(df_calibration, df_calibration_subgroup) |>
    dplyr::mutate(
      difference = predicted - observed,
      abs_difference_pp = abs(difference) * 100,

      sparse = n < 100,

      # flag concerning cells
      calibration_flag = dplyr::case_when(
        abs_difference_pp >= 10 ~ "High priority",
        abs_difference_pp >= 5 ~ "Investigate",
        .default = "Reassuring"
      ),
      screening_issue = !sparse & calibration_flag != "Reassuring"
    )

  # work out a weighted mean absolute calibration error
  df_calibration_summary <- df_rtn |>
    dplyr::summarise(
      n_total = sum(n),
      # weighted_n = sum(weighted_n),

      mean_absolute_error_pp = stats::weighted.mean(
        x = abs(difference) * 100,
        w = weighted_n
      ),

      max_absolute_error_pp = max(abs_difference_pp),

      n_flagged = sum(screening_issue),
      n_sparse = sum(sparse),

      .by = c(type, group)
    ) |>
    dplyr::arrange(desc(mean_absolute_error_pp)) |>
    dplyr::mutate(
      # flag concerning cells
      screening_issue = n_flagged > 0 | mean_absolute_error_pp >= 5
    ) |>
    dplyr::arrange(dplyr::desc(mean_absolute_error_pp))

  # plot results for each predictor
  calibration_plots <- purrr::map(
    .x = predictors,
    .f = \(.x) {
      df_rtn |>
        dplyr::filter(type == .x) |>
        dplyr::arrange(group, predicted) |>
        ggplot2::ggplot(
          mapping = ggplot2::aes(
            x = predicted,
            y = observed,
            group = group,
            colour = group
          )
        ) +
        ggplot2::geom_abline(
          intercept = 0,
          slope = 1,
          linetype = "dashed",
          colour = "grey50"
        ) +
        ggplot2::geom_line(linewidth = 0.8) +
        ggplot2::geom_point(size = 3) +
        ggplot2::coord_equal() +
        ggplot2::scale_x_continuous(
          labels = scales::label_percent(),
          limits = c(0, 1)
        ) +
        ggplot2::scale_y_continuous(
          labels = scales::label_percent(),
          limits = c(0, 1)
        ) +
        ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
        ggplot2::labs(
          title = glue::glue("Calibration: **{outcome}** by **{.x}**"),
          x = "Predicted",
          y = "Observed",
          subtitle = "Subgroup calibration plot"
        ) +
        ggplot2::theme(
          plot.title = ggtext::element_markdown()
        )
    }
  )

  names(calibration_plots) <- predictors

  # work out if any issues flagged
  issues <- any(df_calibration_summary$screening_issue, na.rm = TRUE)

  # update the user
  if (issues) {
    cli::cli_alert_danger("Possible model calibration issues detected")
  } else {
    cli::cli_alert_success("No model calibration issues detected")
  }

  return(list(
    issues = issues,
    df = df_rtn,
    df_summary = df_calibration_summary,
    plots = calibration_plots
  ))
}

#' Conduct sensitivity analyses using interaction models
#'
#' @description
#' Fits alternative survey-weighted logistic regression models, each adding a specified interaction to the primary model. Compares adjusted marginal differences against the primary model and flags potentially important changes.
#'
#' @param model A fitted `survey::svyglm` model representing the primary analysis
#' @param predictors Character vector of predictors for marginal comparisons
#' @param interactions Character vector of interaction terms, (e.g., `"frailty:patient_unpaidcarer"`), fitted separately.
#' @param threshold_pp Numeric threshold for flagging absolute changes in percentage points. Defaults to 3.
#'
#' @returns A list containing:
#' - `issues` logical indicating whether any comparisons were flagged
#' - `models` Named list of primary and interaction models
#' - `df` Tibble of sensitivity comparisons and screening flags
#' - `df_summary` Tibble summarising flagged comparisons by model
#'
#' @details
#' Comparisons are flagged when their direction changes or their absolute difference from the primary estimate exceeds `threshold_pp`. The threshold is a pragmatic screening criterion, not a statistical test.
q04_model_sensitivity <- function(
  model,
  predictors = NULL,
  interactions = NULL,
  threshold_pp = 3
) {
  # prepare information
  formula <- stats::formula(model)
  design <- model$survey.design |> srvyr::as_survey_design()

  if (is.null(predictors)) {
    predictors <- all.vars(stats::delete.response(stats::terms(formula)))
  }

  # fit alternative specifications
  models <- purrr::map(
    .progress = "Fitting alternative specifications",
    .x = interactions,
    .f = \(.x) {
      survey::svyglm(
        formula = stats::update(
          old = formula,
          new = stats::as.formula(paste(". ~ .+", .x))
        ),
        design = design,
        family = stats::quasibinomial()
      )
    }
  )

  names(models) <- interactions

  models <- c(
    list(Primary = model),
    models
  )

  # extract marginal comparisons
  df_results <- purrr::imap_dfr(
    .progress = "Extracting marginal comparisons",
    .x = models,
    .f = \(.x, .y) {
      q04_model_sensitivity_extract(
        model = .x,
        predictors = predictors
      ) |>
        dplyr::mutate(model = .y)
    }
  ) |>
    dplyr::bind_rows()

  # extract primary estimates
  df_primary <- df_results |>
    dplyr::filter(model == "Primary") |>
    dplyr::select(term, contrast, primary_estimate_pp = estimate_pp)

  # compare estimates
  df_comparison <- df_results |>
    dplyr::filter(model != "Primary") |>
    dplyr::left_join(
      y = df_primary,
      by = c("term", "contrast")
    ) |>
    dplyr::mutate(
      change_pp = estimate_pp - primary_estimate_pp,
      abs_change_pp = abs(change_pp),
      direction_changed = sign(estimate_pp) != sign(primary_estimate_pp),
      sensitivity_flag = direction_changed | abs_change_pp >= threshold_pp
    )

  # summarise
  df_summary <- df_comparison |>
    dplyr::summarise(
      n_flagged = sum(sensitivity_flag),
      max_change_pp = max(abs_change_pp),
      issues = any(sensitivity_flag),
      .by = model
    )

  # update the user
  if (any(df_summary$issues)) {
    cli::cli_alert_info(
      "Some interaction terms meet or exceed current model precision"
    )
  } else {
    cli::cli_alert_success(
      "Interaction terms do not provide significantly better models"
    )
  }

  return(list(
    issues = any(df_summary$issues),
    models = models,
    df = df_comparison,
    df_summary = df_summary
  ))
}

#' Extract adjusted marginal comparisons for sensitivity analysis
#'
#' @description
#' Calculates average marginal comparisons for specified predictors from a survey-weighted logistic regression model. Estimates and confidence intervals are additionally expressed as percentage-point differences.
#'
#' @param model A fitted `survey::svyglm` model
#' @param predictors Character vector of predictor variable names
#'
#' @returns A tibble containing marginal comparisons, standard errors, confidence intervals and percentage-point estimates.
q04_model_sensitivity_extract <- function(model, predictors) {
  purrr::map(
    .x = predictors,
    .f = \(.x) {
      vars_list <- stats::setNames(list("reference"), .x)

      marginaleffects::avg_comparisons(
        model = model,
        variables = vars_list,
        type = "response",
        wts = model$survey.design$variables$weight
      ) |>
        tibble::as_tibble() |>
        dplyr::mutate(
          estimate_pp = estimate * 100,
          conf_low_pp = conf.low * 100,
          conf_high_pp = conf.high * 100
        )
    }
  ) |>
    dplyr::bind_rows()
}
