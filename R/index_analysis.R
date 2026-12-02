# prepare functions
here::here("R", "index_analysis_functions.R") |> source()

# load data
df <- read_index_data()
df_gp <- prepare_gp_lookup()
ss <- read_survey_spec()

# prepare the data
df2 <-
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
  )

# df_svy <- df2 |> srvyr::as_survey_design(weights = weight)

# Question 2: EQ-5D -----------------------------------------------------------
# get a tibble and plot of eq-5d responses
resp <- q02_eq5d_plot(df = df2, ss = ss, remove_nas = TRUE)
resp$df
resp$plot

# calculate EQ-5D-3L values (health states) ----
df3 <- df2 |> q02_eq5d_healthstate()

# how many people in each category?
eq5d_summary <-
  df3 |>
  dplyr::mutate(
    eq5d_band = cut(
      eq5d_value,
      breaks = c(-Inf, 0, 0.5, 0.8, Inf),
      labels = c(
        "Worse than dead\n(< 0)",
        "Significant impairment\n(0.0 to 0.5)",
        "Moderate impairment\n(0.5 to 0.8)",
        "Near full health\n(0.8+)"
      )
    )
  ) |>
  srvyr::as_survey_design(weights = weight) |>
  srvyr::group_by(eq5d_band) |>
  srvyr::summarise(
    n = srvyr::survey_total(vartype = NULL),
    p = srvyr::survey_mean(vartype = NULL)
  ) |>
  # prepare labels
  dplyr::mutate(
    p_c = scales::percent(p, accuracy = 0.1),
    label = glue::glue("\n{eq5d_band}\n{p_c} of respondents") |>
      stringr::str_wrap(width = 22)
  )

y_val <- 1.8

df3 |>
  dplyr::filter(!is.na(eq5d_value)) |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = eq5d_value, weight = weight)) +
  ggplot2::geom_vline(xintercept = 0, colour = "#b71540", alpha = 0.5) +
  ggplot2::annotate(
    geom = "text",
    x = min(df3$eq5d_value, na.rm = TRUE) / 2,
    y = y_val,
    label = eq5d_summary$label[1],
    hjust = 0.5
  ) +
  ggplot2::geom_vline(xintercept = 0.5, colour = "#e58e26", alpha = 0.5) +
  ggplot2::annotate(
    geom = "text",
    x = 0.5 / 2,
    y = y_val,
    label = eq5d_summary$label[2],
    hjust = 0.5
  ) +
  ggplot2::geom_vline(xintercept = 0.8, colour = "#079992", alpha = 0.5) +
  ggplot2::annotate(
    geom = "text",
    x = 0.5 + ((0.8 - 0.5) / 2),
    y = y_val,
    label = eq5d_summary$label[3],
    hjust = 0.5
  ) +
  ggplot2::annotate(
    geom = "text",
    x = 0.9,
    y = y_val,
    label = eq5d_summary$label[4]
  ) +
  ggplot2::geom_density(fill = "#6a89cc", alpha = 0.6) +
  ggplot2::scale_x_continuous(
    # limits = c(min(df3$eq5d_value), 1),
    breaks = c(min(df3$eq5d_value, na.rm = TRUE), 0, 0.5, 0.8, 1),
    labels = c(
      min(df3$eq5d_value, na.rm = TRUE) |> round(digits = 1),
      0,
      0.5,
      0.8,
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
    # title = "Many respondents report their health to be 'worse than dead'",
    title = glue::glue(
      "Nearly 40% of respondents reported their health to be 'worse than dead'"
    ),
    subtitle = stringr::str_wrap(
      "EQ-5D-3L health states can be summarised by a single number (EQ-5D value) which reflects how good or bad a health state is according to the preferences of the general population",
      width = 150
    ),
    caption = "Density plot of weighted EQ-5D-3L values with weighted proportions by arbitrary thresholds of 0, 0.5, and 0.8"
  )
