# prepare functions
here::here("R", "index_analysis_functions.R") |> source()

# load the data
df <- read_df(reload = FALSE)
ss <- read_survey_spec()


# Question 2: EQ-5D -----------------------------------------------------------

# facetted bar plot ----
# get a tibble and plot of eq-5d responses
resp <- q02_eq5d_plot(df = df, ss = ss, remove_nas = TRUE)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_categories")

# extreme health states ----
# respondents reporting perfect health and those with worst health
resp <- q02_eq5d_extremes(df = df)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_extremes")

# density plot of health utility ----------------------------------------------
## calculate eq5d values and plot as density ----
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
save_plot(p = resp$plot, filename = "q02_eq5d_dist_ltc", height = 30)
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
