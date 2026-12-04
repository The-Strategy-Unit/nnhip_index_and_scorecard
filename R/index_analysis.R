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
df |> dplyr::filter(is.na(frailty)) |> dplyr::count()

# facet the plot on: sex ----
resp <- q02_eq5d_distribution_plot(
  df = df |>
    dplyr::filter(sex %in% c("Female", "Male", "I would prefer not to say")),
  group_var = "sex",
  str_title = "Only modest differences in EQ-5D utility score distributions were observed by sex"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_sex", height = 25)
df |> dplyr::filter(is.na(sex)) |> dplyr::count()


# facet the plot on: carer ----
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
df |> dplyr::filter(is.na(patient_unpaidcarer)) |> dplyr::count()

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

# facet the plot on: age group (wider bands) ----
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
df |> dplyr::filter(is.na(age)) |> dplyr::summarise(n = dplyr::n())

# facet the plot on: imd quintile ----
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
df |> dplyr::filter(is.na(imd_quintile)) |> dplyr::count()

# facet the plot on: broad ethnic group ----
resp <- q02_eq5d_distribution_plot(
  df = df |> dplyr::filter(!is.na(aboutyou_ethnicity_cat)),
  group_var = "aboutyou_ethnicity_cat",
  y_val = 1.7,
  str_title = "Only modest variation in EQ-5D utility score distributions was observed across broad ethnic groups"
)
resp$df
resp$plot
save_plot(p = resp$plot, filename = "q02_eq5d_dist_ethnic", height = 32)
df |> dplyr::filter(is.na(aboutyou_ethnicity_cat)) |> dplyr::count()
