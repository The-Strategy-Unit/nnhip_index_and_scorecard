# prepare functions
here::here("R", "index_analysis_functions.R") |> source()

# load the data
df <- read_df(reload = FALSE)
ss <- read_survey_spec()


# Question 2: EQ-5D -----------------------------------------------------------

## facetted bar plot ----
# get a tibble and plot of eq-5d responses
resp <- q02_eq5d_plot(df = df, ss = ss, remove_nas = TRUE)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_categories")

## extreme health states ----
# respondents reporting perfect health and those with worst health
resp <- q02_eq5d_extremes(df = df)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_extremes")

## density plot of health utility ----------------------------------------------
### calculate eq5d values and plot as density ----
resp <- q02_eq5d_distribution_plot(
  df = df,
  group_var = NULL,
  str_title = "Nearly 40% of respondents had an EQ-5D health utility value below zero"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_all")
# how many responses removed for incomplete values
df |> dplyr::filter(is.na(eq5d_value)) |> dplyr::count()

## facet the plot on: frailty ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::mutate(
      frailty = forcats::fct_relabel(.f = frailty, .fun = \(.x) {
        glue::glue("HFRS frailty: {.x}")
      })
    ),
  group_var = "frailty",
  str_title = "Higher frailty was associated with substantially poorer EQ-5D utility scores"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_frailty")
df |> dplyr::filter(is.na(frailty) & !is.na(eq5d_value)) |> dplyr::count()

## facet the plot on: sex ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(sex %in% c("Female", "Male", "I would prefer not to say")),
  group_var = "sex",
  str_title = "Only modest differences in EQ-5D utility score distributions were observed by sex"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_sex", height = 25)
df |> dplyr::filter(is.na(sex) & !is.na(eq5d_value)) |> dplyr::count()


## facet the plot on: carer ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(patient_unpaidcarer)) |>
    dplyr::mutate(
      patient_unpaidcarer = forcats::fct_relabel(
        .f = patient_unpaidcarer,
        .fun = \(.x) {
          glue::glue("Unpaid carer: {.x}")
        }
      )
    ),
  group_var = "patient_unpaidcarer",
  y_val = 2,
  str_title = "Respondents with unpaid carers were substantially more likely to report health states with negative EQ-5D utility values"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_carer", height = 25)
df |>
  dplyr::filter(is.na(patient_unpaidcarer) & !is.na(eq5d_value)) |>
  dplyr::count()

# # facet the plot on: age group
# resp <- q02_eq5d_distribution_plot(
#   df = df |>
#     dplyr::filter(!is.na(age)) |>
#     dplyr::mutate(
#       age = forcats::fct_relabel(
#         .f = age,
#         .fun = \(.x) {
#           glue::glue("Age group: {.x}")
#         }
#       )
#     ),
#   group_var = "age",
#   y_val = 2,
#   # str_title = "Respondents with unpaid carers were more likely report EQ-5D health utility values below zero, compared with respondents without a carer and those who did not know if they had a carer"
# )
# resp$df
# resp$plot

## facet the plot on: age group (wider bands) ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(age)) |>
    dplyr::mutate(
      age = forcats::fct_collapse(
        .f = age,
        "Age group: 18 to 34" = c("18 to 24", "25 to 34"),
        "Age group: 35 to 54" = c("35 to 44", "45 to 54"),
        "Age group: 55 to 74" = c("55 to 64", "65 to 74"),
        "Age group: 75+" = c("75 to 84", "85+")
      )
    ),
  group_var = "age",
  y_val = 2,
  str_title = "Negative EQ-5D utility scores were common across all age groups, with no clear increase in older respondents"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_age", height = 31)
# removed records
df |>
  dplyr::filter(is.na(age) & !is.na(eq5d_value)) |>
  dplyr::summarise(n = dplyr::n())

## facet the plot on: imd quintile ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(imd_quintile)) |>
    dplyr::mutate(
      imd_quintile = imd_quintile |>
        as.character() |>
        forcats::fct(levels = c("1", "2", "3", "4", "5")) |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("IMD quintile: {.x}")
        })
    ),
  group_var = "imd_quintile",
  y_val = 1.8,
  str_title = "A clear deprivation gradient was observed in EQ-5D utility scores",
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_imd", height = 31)
df |> dplyr::filter(is.na(imd_quintile) & !is.na(eq5d_value)) |> dplyr::count()

## facet the plot on: broad ethnic group ----
resp <- q02_eq5d_distribution_plot(
  df = df |> dplyr::filter(!is.na(aboutyou_ethnicity_cat)),
  group_var = "aboutyou_ethnicity_cat",
  y_val = 1.7,
  str_title = "Only modest variation in EQ-5D utility score distributions was observed across broad ethnic groups"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_ethnic", height = 32)
df |>
  dplyr::filter(is.na(aboutyou_ethnicity_cat) & !is.na(eq5d_value)) |>
  dplyr::count()

## fact the plot on: long-term condition ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(aboutyou_ltc)) |>
    dplyr::mutate(
      aboutyou_ltc = aboutyou_ltc |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("Long-term condition: {.x}")
        })
    ),
  group_var = "aboutyou_ltc",
  y_val = 4,
  str_title = "Respondents with a long-term condition were substantially more likely to have negative EQ-5D utility scores"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_ltc", height = 30)
df |> dplyr::filter(is.na(aboutyou_ltc) & !is.na(eq5d_value)) |> dplyr::count()

## facet the plot on: nhs region ----
resp <- q02_eq5d_distribution_plot(
  df = df,
  group_var = "region_name",
  # y_val = 4,
  # str_title = "Respondents with a long-term condition were substantially more likely to have negative EQ-5D utility scores"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_nhsr", height = 30)
df |> dplyr::filter(is.na(aboutyou_ltc) & !is.na(eq5d_value)) |> dplyr::count()
# too busy to display

# Question 3: EQ-VAS ----------------------------------------------------------------------

## initial histogram to show 'heaping' ----
plot <- q03_eqvas_hist(df = df, emphasis = NULL)
plot
save_plot(p = plot, filename = "q03_eqvas_hist")
df |> dplyr::filter(is.na(eq_vas)) |> dplyr::count()

plot <- q03_eqvas_hist(df = df, emphasis = "whole")
plot
save_plot(p = plot, filename = "q03_eqvas_hist_whole")

plot <- q03_eqvas_hist(df = df, emphasis = "small")
plot
save_plot(p = plot, filename = "q03_eqvas_hist_small")

## density plot of EQ-VAS -----------------------------------------------------
### facet the plot on: nothing ----
resp <- q03_eqvas_distribution_plot(df = df, str_title = "", y_val = 0.035)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens")
df |> dplyr::filter(is.na(eq_vas)) |> dplyr::count()
# 5691 removed

### facet the plot on: ltc ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(aboutyou_ltc)) |>
    dplyr::mutate(
      aboutyou_ltc = aboutyou_ltc |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("Long-term condition: {.x}")
        })
    ),
  group_var = "aboutyou_ltc",
  str_title = "Respondents with a long-term condition were far more likely to report EQ-VAS scores below 50",
  y_val = 0.05,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_ltc", height = 30)
df |> dplyr::filter(!is.na(eq_vas), is.na(aboutyou_ltc)) |> dplyr::count()
# 246

### facet the plot on: carer ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(patient_unpaidcarer)) |>
    dplyr::mutate(
      patient_unpaidcarer = forcats::fct_relabel(
        .f = patient_unpaidcarer,
        .fun = \(.x) {
          glue::glue("Unpaid carer: {.x}")
        }
      )
    ),
  group_var = "patient_unpaidcarer",
  str_title = "",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_carer", height = 25)
df |>
  dplyr::filter(!is.na(eq_vas), is.na(patient_unpaidcarer)) |>
  dplyr::count()
# 1877

### facet the plot on: imd ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(imd_quintile)) |>
    dplyr::mutate(
      imd_quintile = imd_quintile |>
        as.character() |>
        forcats::fct(levels = c("1", "2", "3", "4", "5")) |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("IMD quintile: {.x}")
        })
    ),
  group_var = "imd_quintile",
  str_title = "A clear deprivation gradient was observed in EQ-VAS scores",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_imd", height = 32)
df |> dplyr::filter(!is.na(eq_vas), is.na(imd_quintile)) |> dplyr::count()
# 39

### facet the plot on: frailty ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::mutate(
      frailty = forcats::fct_relabel(.f = frailty, .fun = \(.x) {
        glue::glue("HFRS frailty: {.x}")
      })
    ),
  group_var = "frailty",
  str_title = "",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_frailty", height = 28)
df |> dplyr::filter(!is.na(eq_vas), is.na(frailty)) |> dplyr::count()
# 0

### facet the plot on: ethnicity ----
resp <- q03_eqvas_distribution_plot(
  df = df |> dplyr::filter(!is.na(aboutyou_ethnicity_cat)),
  group_var = "aboutyou_ethnicity_cat",
  str_title = "EQ-VAS scores varied little across broad ethnic groups",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_ethnicity", height = 30)
df |>
  dplyr::filter(!is.na(eq_vas), is.na(aboutyou_ethnicity_cat)) |>
  dplyr::count()
# 162

### facet the plot on: sex ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::filter(sex %in% c("Female", "Male", "I would prefer not to say")),
  group_var = "sex",
  str_title = "Only modest differences in EQ-VAS scores were observed by sex",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_sex", height = 25)
df |> dplyr::filter(!is.na(eq_vas), is.na(sex)) |> dplyr::count()
# 5

### facet the plot on: age ----
resp <- q03_eqvas_distribution_plot(
  df = df |>
    dplyr::filter(!is.na(age)) |>
    dplyr::mutate(
      age = forcats::fct_collapse(
        .f = age,
        "Age group: 18 to 34" = c("18 to 24", "25 to 34"),
        "Age group: 35 to 54" = c("35 to 44", "45 to 54"),
        "Age group: 55 to 74" = c("55 to 64", "65 to 74"),
        "Age group: 75+" = c("75 to 84", "85+")
      )
    ),
  group_var = "age",
  str_title = "Older respondents were not more likely to report lower EQ-VAS scores",
  y_val = 0.04,
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q03_eqvas_dens_age", height = 28)
df |> dplyr::filter(!is.na(eq_vas), is.na(age)) |> dplyr::count()
# 5

## look at correlation between EQ-5D and EQ-VAS ----
# regular scatterplot
plot <- q03_eq5d_eqvas_heatmap(
  df = df,
  type = "point",
  str_title = "The relationship between EQ-VAS and EQ-5D is difficult to see in the raw data"
)
plot
save_plot(p = plot, filename = "q03_eq5d_eqvas_heatmap1")

# heatmap
plot <- q03_eq5d_eqvas_heatmap(
  df = df,
  type = "heatmap",
  str_title = "Areas of highest response density reveal a positive relationship"
)
plot
save_plot(p = plot, filename = "q03_eq5d_eqvas_heatmap2")

# heatmap with trendline
plot <- q03_eq5d_eqvas_heatmap(
  df = df,
  type = "heatmap",
  str_title = "EQ-VAS scores generally increase as EQ-5D utility values increase",
  se = TRUE
)
plot
save_plot(p = plot, filename = "q03_eq5d_eqvas_heatmap3")

# Question 4: Health confidence -----------------------------------------------
# 4 sub-questions with the same 5-point likert scale (Strongly agree to Strongly disagree)
# diverging stacked bar charts?

# list out the questions involved in the EQ-5D
vec_q <- c(
  "patient_healthconfsc_1",
  "patient_healthconfsc_2",
  "patient_healthconfsc_3",
  "patient_healthconfsc_4"
)

## national health confidence -------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_overall <- summarise_by_question(
  df = df,
  ss = ss,
  vec_q = vec_q,
  group_var = NULL
)

### simple waffle plot - focus on 'agree' -------------------------------------
resp <- q04_waffle_plot(
  df_summary = df_summary_overall,
  focus_question = NULL,
  focus_response = "Agree",
  person_size = 20,
  colour_subtle_ratio = 0.8,
  str_title = "Overall health confidence is generally positive",
  str_caption = "Proportions are weighted. Figures in brackets show unweighted respondent counts"
)
resp$plot
resp$df_waffle
resp$df_labels
save_plot(
  p = resp$plot,
  filename = "q04_hc_waffle_agree",
  save_rds = FALSE,
  height = 20
)

### simple waffle plot - focus on 'involved in decisions' ---------------------
resp <- q04_waffle_plot(
  df_summary = df_summary_overall,
  focus_question = "I am involved in decisions about me",
  focus_response = NULL,
  person_size = 20,
  colour_subtle_ratio = 0.8,
  str_title = "The strongest result is involvement in decision-making",
  str_caption = "Proportions are weighted. Figures in brackets show unweighted respondent counts"
)
resp$plot
resp$df_waffle
resp$df_labels
resp$df_labels_question
save_plot(
  p = resp$plot,
  filename = "q04_hc_waffle_decisionmaking",
  save_rds = FALSE,
  height = 20
)

### simple waffle plot - focus on 'I can look after my health' ----------------
resp <- q04_waffle_plot(
  df_summary = df_summary_overall,
  focus_question = "I can look after my health",
  focus_response = NULL,
  person_size = 20,
  colour_subtle_ratio = 0.8,
  str_title = "Confidence in self-management is notably lower",
  str_caption = "Proportions are weighted. Figures in brackets show unweighted respondent counts"
)
resp$plot
resp$df_waffle
resp$df_labels
resp$df_labels_question
save_plot(
  p = resp$plot,
  filename = "q04_hc_waffle_selfmanagement",
  save_rds = FALSE,
  height = 20
)


### stacked diverging bar chart -----------------------------------------------
resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_overall,
  str_title = "Responses to four statements about health confidence, showing the percentage who agreed, disagreed or selected a neutral response",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 0.7
)
resp$df |> dput() |> clipr::write_clip()
resp$plot
resp$plot_main

save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_national",
  save_rds = FALSE
)
df |> dplyr::filter(is.na())

## summarise by age -----------------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_age <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(age)) |>
    dplyr::mutate(
      age = forcats::fct_collapse(
        .f = age,
        "18 to 34" = c("18 to 24", "25 to 34"),
        "35 to 54" = c("35 to 44", "45 to 54"),
        "55 to 74" = c("55 to 64", "65 to 74"),
        "75+" = c("75 to 84", "85+")
      )
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "age"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_age,
  group_var = "age",
  str_title = "Health confidence by age group",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.5
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_age",
  save_rds = FALSE,
  height = 25
)
df |> dplyr::count(age)

## summarise by sex -----------------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_sex <- summarise_by_question(
  # df = df |> dplyr::filter(!is.na(sex)),
  df = df,
  ss = ss,
  vec_q = vec_q,
  group_var = "sex"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_sex,
  group_var = "sex",
  str_title = "Health confidence by sex",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.3,
  nudge_x_strongdisagree = 9
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_sex",
  save_rds = FALSE,
  height = 22
)
df |> dplyr::count(sex)

## summarise by ethnicity -----------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_ethnicity <- summarise_by_question(
  # df = df |> dplyr::filter(!is.na(aboutyou_ethnicity_cat)),
  df = df,
  ss = ss,
  vec_q = vec_q,
  group_var = "aboutyou_ethnicity_cat"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_ethnicity,
  group_var = "aboutyou_ethnicity_cat",
  str_title = "Health confidence by ethnic group",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.6
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_ethnicity",
  save_rds = FALSE,
  height = 28
)
df |> dplyr::count(aboutyou_ethnicity_cat)

## summarise by frailty -------------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_frailty <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(frailty)) |>
    dplyr::mutate(
      frailty = forcats::fct_relabel(.f = frailty, .fun = \(.x) {
        glue::glue("HFRS frailty: {.x}")
      })
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "frailty"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_frailty,
  group_var = "frailty",
  str_title = "Health confidence by Hospital Frailty Risk Score",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.2,
  nudge_x_strongdisagree = 5
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_frailty",
  save_rds = FALSE
)
df |> dplyr::count(frailty)

## summarise by deprivation ---------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_imd <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(imd_quintile)) |>
    dplyr::mutate(
      imd_quintile = imd_quintile |>
        as.character() |>
        forcats::fct(levels = c("1", "2", "3", "4", "5")) |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("IMD quintile: {.x}")
        })
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "imd_quintile"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_imd,
  group_var = "imd_quintile",
  str_title = "Health confidence by neighbourhood deprivation",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.8
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_imd",
  save_rds = FALSE,
  height = 24
)
df |> dplyr::count(imd_quintile)

## summarise by unpaid carer --------------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_carer <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(patient_unpaidcarer)) |>
    dplyr::mutate(
      patient_unpaidcarer = forcats::fct_relabel(
        .f = patient_unpaidcarer,
        .fun = \(.x) {
          glue::glue("Unpaid carer: {.x}")
        }
      )
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "patient_unpaidcarer"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_carer,
  group_var = "patient_unpaidcarer",
  str_title = "Health confidence by unpaid carer status",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.5
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_carer",
  save_rds = FALSE
)
df |> dplyr::count(patient_unpaidcarer)


## summarise by long-term condition -------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_ltc <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(aboutyou_ltc)) |>
    dplyr::mutate(
      aboutyou_ltc = aboutyou_ltc |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("Long-term condition: {.x}")
        })
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "aboutyou_ltc"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_ltc,
  group_var = "aboutyou_ltc",
  str_title = "Health confidence by long-term condition status",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.8,
  nudge_x_strongdisagree = 6
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_ltc",
  save_rds = FALSE,
  height = 25
)
df |> dplyr::count(aboutyou_ltc)

## summarise by care co-ordinator ---------------------------------------------
# prepare data (quicker for iterative changes)
df_summary_coordinator <- summarise_by_question(
  df = df |>
    # dplyr::filter(!is.na(patient_coordinator)) |>
    dplyr::mutate(
      patient_coordinator = patient_coordinator |>
        forcats::fct_relabel(.fun = \(.x) {
          glue::glue("Care co-ordinator: {.x}")
        })
    ),
  ss = ss,
  vec_q = vec_q,
  group_var = "patient_coordinator"
)

resp <- q04_healthconf_plot(
  df = df,
  ss = ss,
  df_summary = df_summary_coordinator,
  group_var = "patient_coordinator",
  str_title = "Health confidence by named care coordinator status",
  str_caption = "Bars and figures show weighted proportions",
  nudge_y_labels = 1.5,
  nudge_x_strongdisagree = 5
)
resp$plot
resp$df |> dput() |> clipr::write_clip()
save_plot(
  p = resp$plot,
  filename = "q04_healthconf_sbc_coordinator",
  save_rds = FALSE
)
df |> dplyr::count(patient_coordinator)

## modelling ------------------------------------------------------------------

# NB, I have custom .svg images using the unpaid carer as an example, showing:
# 1. A simplified version of the stacked bar charts, focused on unpaid carer and
#    outcome 1 'I know enough about my health'
# 2. An annotated version showing the pp difference between levels 'No' and 'Yes'
# 3. An annotated version showing the pp difference between levels 'No' and 'I don't know'

# get the details for outcome 1
model_o1 <- q04_model(
  df = df,
  outcome = "outcome1_knowledge",
  str_title = "Health confidence: **I know enough about my health**"
)

model_o1$df |> dput() |> clipr::write_clip()
model_o1$df |> View()
model_o1$plot_forest
model_o1$plot_dumbbell

### explain model p4: simple dots on the plot ---------------------------------
# use example of unpaid carers
p <- model_o1$df |>
  dplyr::filter(term == "patient_unpaidcarer") |>
  q04_model_dumbbellplot(
    str_title = "Health confidence: **I know enough about my health**",
    symmetric_xaxis = FALSE,
    x_axis_range = c(-20, 5),
    plot_labels = FALSE,
    plot_adjusted = FALSE,
    plot_ci = FALSE,
    str_caption = ""
  )
save_plot(p = p, filename = "q04_model_explain_4", save_rds = FALSE)

### explain model p5: dots and ci on the plot ---------------------------------
p <- model_o1$df |>
  dplyr::filter(term == "patient_unpaidcarer") |>
  q04_model_dumbbellplot(
    str_title = "Health confidence: **I know enough about my health**",
    symmetric_xaxis = FALSE,
    x_axis_range = c(-20, 5),
    plot_labels = FALSE,
    plot_adjusted = FALSE,
    plot_ci = TRUE,
    str_caption = ""
  )
save_plot(p = p, filename = "q04_model_explain_5", save_rds = FALSE)

### explain model p6: add adjusted points ------------------------------------
p <- model_o1$df |>
  dplyr::filter(term == "patient_unpaidcarer") |>
  q04_model_dumbbellplot(
    str_title = "Health confidence: **I know enough about my health**",
    symmetric_xaxis = FALSE,
    x_axis_range = c(-20, 5),
    plot_labels = FALSE,
    plot_adjusted = TRUE,
    plot_ci = TRUE,
    str_caption = ""
  )
save_plot(p = p, filename = "q04_model_explain_6", save_rds = FALSE)

### save the full plot - outcome 1 --------------------------------------------
save_plot(
  p = model_o1$plot_dumbbell,
  filename = "q04_model_outcome1",
  save_rds = FALSE,
  height = 30
)

### assumption checks for outcome 1 -------------------------------------------
o1_checks <- q04_model_check_assumptions(model = model_o1$list_models$mod_full)

### save details for o1 -------------------------------------------------------
# NB, these processes take a long time and produce files over 2GB in size, so not pursuing
# store_data(object = model_o1, filename = "model_o1")
# store_data(object = o1_checks, filename = "o1_checks")

# # read details if coming late
# model_o1 <- load_data(filename = "model_o1")

## outcome 2 - self-care ------------------------------------------------------
# get the details for outcome 2
model_o2 <- q04_model(
  df = df,
  outcome = "outcome2_lookafter",
  str_title = "Health confidence: **I can look after my health**"
)

model_o2$plot_forest
model_o2$plot_dumbbell
model_o2$df |> dput() |> clipr::write_clip()
model_o2$df |> View()

### save the full plot - outcome 2 --------------------------------------------
save_plot(
  p = model_o2$plot_dumbbell,
  filename = "q04_model_outcome2",
  save_rds = FALSE,
  height = 30
)

### assumption checks for outcome 2 -------------------------------------------
o2_checks <- q04_model_check_assumptions(model = model_o2$list_models$mod_full)
o2_checks$calibration$df_summary |> dput() |> clipr::write_clip()
o2_checks$calibration$plots

## outcome 3 - getting help ---------------------------------------------------
# get the details for outcome 3
model_o3 <- q04_model(
  df = df,
  outcome = "outcome3_help",
  str_title = "Health confidence: **I can get the right help if I need it**"
)

model_o3$plot_forest
model_o3$plot_dumbbell
model_o3$df |> dput() |> clipr::write_clip()
model_o3$df |> View()

### save the full plot - outcome 3 --------------------------------------------
save_plot(
  p = model_o3$plot_dumbbell,
  filename = "q04_model_outcome3",
  save_rds = FALSE,
  height = 30
)

### assumption checks for outcome 3 -------------------------------------------
o3_checks <- q04_model_check_assumptions(model = model_o3$list_models$mod_full)


o3_checks$calibration$plots
o3_checks$calibration$df_summary |> View()
o3_checks$calibration$df |> dput() |> clipr::write_clip()

## outcome 4 - involved in decisions ------------------------------------------
# get the details for outcome 4
model_o4 <- q04_model(
  df = df,
  outcome = "outcome4_involved",
  str_title = "Health confidence: **I am involved in decisions about me**"
)

model_o4$plot_forest
model_o4$plot_dumbbell
model_o4$df |> dput() |> clipr::write_clip()
model_o4$df |> View()

### save the full plot - outcome 3 --------------------------------------------
save_plot(
  p = model_o4$plot_dumbbell,
  filename = "q04_model_outcome4",
  save_rds = FALSE,
  height = 30
)

### assumption checks for outcome 4 -------------------------------------------
o4_checks <- q04_model_check_assumptions(model = model_o4$list_models$mod_full)

o4_checks$calibration$plots
o4_checks$calibration$df_summary |> View()
o4_checks$calibration$df |> dput() |> clipr::write_clip()

# Question 5: Satisfaction ----------------------------------------------------

# histogram of responses
srvy_des <- df |> srvyr::as_survey_design(weights = weight)

# how many excluded
df |> dplyr::count(patient_wellby)
# 930

q05_satisfaction_column_plot <- function(
  df,
  ss,
  df_summary = NULL,
  conf_int = FALSE,
  str_title = NULL,
  str_subtitle = NULL,
  str_caption = NULL
) {
  # calculate a summary if not provided
  if (is.null(df_summary)) {
    df_summary <- summarise_by_question(
      df = df |>
        dplyr::mutate(
          patient_wellby = patient_wellby |>
            as.character() |>
            forcats::fct(
              levels = c("0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10")
            )
        ),
      ss = ss,
      remove_nas = TRUE,
      vec_q = "patient_wellby",
      vartype = "ci"
    )
  }

  # add a label column
  df_summary <- df_summary |>
    dplyr::mutate(label = scales::percent(x = p, accuracy = 0.1))

  # prepare the labels
  if (is.null(str_title)) {
    str_title <- "How satisfied are people with their lives?"
  }
  if (is.null(str_subtitle)) {
    str_subtitle <- "Distribution of self-reported life satisfaction scores, from **0 (completely dissatisfied)** to **10 (completely satisfied)**"
  }
  if (is.null(str_caption)) {
    str_caption <- "Bars show survey-weighted proportions of respondents selecting each score."
    if (conf_int) {
      str_caption <- glue::glue(
        "{str_caption} Error bars represent 95% confidence intervals."
      )
    }
  }

  # construct the plot
  p <- df_summary |>
    ggplot2::ggplot(mapping = ggplot2::aes(x = question)) +
    # columns
    ggplot2::geom_col(
      mapping = ggplot2::aes(y = p),
      width = 0.9,
      fill = "#74B9FF",
      colour = "#3984C6"
    )

  # add confidence intervals if requested
  if (conf_int) {
    p <- p +
      ggplot2::geom_errorbar(
        mapping = ggplot2::aes(ymin = p_low, ymax = p_upp),
        colour = "#485460",
        linewidth = 0.5,
        width = 0.15
      )
  }

  # continue constructing the plot
  p <- p +
    # labels
    ggplot2::geom_text(
      mapping = ggplot2::aes(x = question, y = p, label = label),
      nudge_y = 0.01
    ) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::theme_minimal(base_size = 18, base_family = "sans") +
    ggplot2::theme(
      # gridlines
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      # axis text
      axis.text.y = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(
        margin = ggplot2::margin(t = 15, unit = "pt")
      ),
      # labels
      plot.title = ggtext::element_markdown(),
      plot.subtitle = ggtext::element_markdown(),
      plot.caption = ggtext::element_markdown()
    ) +
    ggplot2::labs(
      title = str_title,
      subtitle = str_subtitle,
      caption = str_caption,
      x = "Life satisfaction",
      y = NULL
    )

  return(list(df = df_summary, plot = p))
}

# TODO: add optional views for:
# 1. mean and 95% confidence interval band
# 2. highlight satisfied and dissatisfied scores in colour
# both will be used in the summaries by demographic

df_summary <- summarise_by_question(
  df = df |>
    dplyr::mutate(
      patient_wellby = patient_wellby |>
        as.character() |>
        forcats::fct(
          levels = c("0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10")
        )
    ),
  ss = ss,
  remove_nas = TRUE,
  vec_q = "patient_wellby",
  vartype = "ci"
)

q05_satisfaction_column_plot(
  df = df,
  ss = ss,
  df_summary = df_summary,
  conf_int = FALSE
)

test <- df_summary <- summarise_by_question(
  df = df |>
    dplyr::mutate(
      patient_wellby = patient_wellby |>
        as.character() |>
        forcats::fct(
          levels = c("0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10")
        )
    ),
  ss = ss,
  remove_nas = TRUE,
  vec_q = "patient_wellby",
  vartype = "ci",
  group_var = "age"
)

# summarise_by_question_mean
df |>
  dplyr::mutate(
    group = age
  ) |>
  srvyr::as_survey_design(weight = weight) |>
  srvyr::drop_na(patient_wellby) |>
  srvyr::summarise(
    n = srvyr::unweighted(srvyr::n()),
    mean = srvyr::survey_mean(x = patient_wellby, vartype = "ci"),
    satisfied = srvyr::survey_mean(x = patient_wellby >= 7, vartype = "ci"),
    dissatisfied = srvyr::survey_mean(x = patient_wellby <= 3, vartype = "ci"),
    .by = aboutyou_ethnicity_cat
  )
