ui <- function(request) {
  bslib::page_navbar(
    id = "nav_main",
    title = shiny::tags$img(
      src = "logos/nnhip_logo.png",
      style = "height:60px;",
    ),
    window_title = "NNHIP dashboard",

    # theming
    theme = bslib::bs_theme(brand = TRUE, card_bg = "white"),
    header = shiny::tagList(
      shiny::tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "_SUBrand.SyleSheet.css"
      ),
      conductor::useConductor()
    ),

    # documentation section ---------------------------------------------------
    bslib::nav_menu(
      title = span(
        bsicons::bs_icon("book"),
        "Documentation",
        class = "documentation-menu"
      ) |>
        bslib::tooltip(
          "Helpful documents for understanding the measures and completing monthly submisisons",
          options = list(trigger = "hover")
        ),
      align = "right",

      # measurement guide
      bslib::nav_item(
        shiny::tags$a(
          href = "NNHIP measurement guide_v1.2.pdf",
          target = "_blank",
          style = "text-decoration: none; color: inherit;",
          bsicons::bs_icon("file-earmark-pdf"),
          htmltools::span("Measurement guide") |>
            bslib::tooltip(
              "Guidance on how NNHIP measures are defined and how Places should implement them",
              options = list(trigger = "hover")
            )
        )
      ),
      # submission template
      bslib::nav_item(
        shiny::tags$a(
          href = "NNHIPDataCollectionTemplatev1.2.xlsx",
          target = "_blank",
          style = "text-decoration: none; color: inherit;",
          bsicons::bs_icon("file-earmark-spreadsheet"),
          htmltools::span("Submission template") |>
            bslib::tooltip(
              "Excel template for submitting monthly NNHIP data",
              options = list(trigger = "hover")
            )
        )
      )
    ),

    # national section --------------------------------------------------------
    bslib::nav_panel(
      value = "national_view",
      title = shiny::span(
        bsicons::bs_icon("map"),
        "National view",
        class = "nav-national"
      ) |>
        bslib::tooltip(
          "National-level views of NNHIP data, showing key trends, patterns and progress across all Places.",
          options = list(trigger = "hover")
        ),
      bslib::page_sidebar(
        # sidebar ----
        sidebar = bslib::sidebar(
          shiny::div(
            # toggle high-quality data places
            shiny::conditionalPanel(
              condition = "input.national_tabs == 'overview_national' || input.national_tabs == 'demographics' || input.national_tabs == 'national_spaghetti'",
              bslib::input_switch(
                id = "national_high_quality_data_places",
                label = "High-quality data only",
                value = FALSE # off by default
              ) |>
                bslib::tooltip(
                  "A Place is considered high quality if it submitted data in all reporting months (allowing one missing month) and every submitted month contains at least one valid denominator value greater than zero.",
                  options = list(trigger = "hover")
                )
            ),

            # select a month (conditional)
            shiny::conditionalPanel(
              condition = "input.national_tabs == 'overview_national'",
              shiny::selectizeInput(
                inputId = "selected_month_national",
                label = "Comparison month:",
                choices = NULL, # will update this reactively in server.R
                multiple = FALSE
              )
            ),

            # select a demographic (conditional)
            shiny::conditionalPanel(
              condition = "input.national_tabs == 'demographics'",
              shiny::selectizeInput(
                inputId = "selected_demographic",
                label = "Demographic:",
                choices = NULL, # will update this reactively in server.R
                multiple = FALSE
              )
            ),

            # select a metric (conditional)
            shiny::conditionalPanel(
              condition = "input.national_tabs == 'national_spaghetti'",
              # metric select
              shiny::selectizeInput(
                inputId = "selected_metric_national",
                label = "Metric:",
                choices = NULL, # will update this reactively in server.R
                multiple = FALSE
              ),
              # show population-weighted mean control
              bslib::input_switch(
                id = "national_spaghetti_mean",
                label = "Show national mean",
                value = FALSE # off by default
              ) |>
                bslib::tooltip(
                  "Show the national population-weighted mean rate across all Places.",
                  options = list(trigger = "hover")
                ),
              # show median and iqr control
              bslib::input_switch(
                id = "national_spaghetti_median",
                label = "Show median and IQR",
                value = FALSE # off by default
              ) |>
                bslib::tooltip(
                  "Show the median Place rate and the inter-quartile range (IQR).",
                  options = list(trigger = "hover")
                )
            ),

            # bookmark button (conditional)
            shiny::conditionalPanel(
              condition = "input.national_tabs == 'overview_national' || input.national_tabs == 'demographics'",
              shiny::bookmarkButton(label = "Bookmark", width = "100%"),
            ),

            # separator line
            shiny::hr(),

            # show when the data was last updated
            mod_utils_last_updated_ui("national"),

            # SU logo
            shiny::tags$div(
              style = "text-align:center; padding: 10px 0;",
              shiny::tags$img(
                src = "logos/logo_black.svg",
                style = "max-width: 120px; height: auto"
              )
            )
          )
        ),
        # main ----
        bslib::navset_card_tab(
          id = "national_tabs",

          # data caveat ----
          mod_national_information_ui("national_information"),

          # overview metrics ----
          mod_national_overview_ui("national_overview"),

          # engagement plot (disabled for now) ----
          # mod_national_engagement_ui("national_engagement"),

          # demographics plot ----
          mod_national_demographics_ui("national_demographics"),

          # spaghetti plot ----
          mod_national_spaghetti_ui("national_spaghetti"),

          # data coverage table ----
          mod_national_coverage_ui("national_coverage"),

          # change / issues table ----
          mod_national_changelog_ui("national_changelog"),

          # caveat
          bslib::nav_spacer(),
          bslib::nav_item(national_caveat_popover())
        )
      )
    ),

    # place section -----------------------------------------------------------
    bslib::nav_panel(
      value = "place_view",
      title = shiny::span(
        bsicons::bs_icon("pin-map"),
        "Place view",
        class = "nav-place"
      ) |>
        bslib::tooltip(
          "Place-level views of NNHIP data, showing local patterns, progress and variation across individual Places.",
          options = list(trigger = "hover")
        ),
      bslib::page_sidebar(
        # sidebar ----
        sidebar = bslib::sidebar(
          id = "place_sidebar",
          shiny::div(
            # select a place (always visible)
            shiny::selectizeInput(
              inputId = "selected_place",
              label = "Place:",
              # choices = places,
              choices = NULL, # will update this reactively in server.R
              multiple = FALSE
            ),

            # select a metric (conditional)
            shiny::conditionalPanel(
              condition = "input.place_tabs == 'funnel_plot' || input.place_tabs == 'spaghetti_plot'",
              # condition = "input.place_tabs == 'funnel_plot'",
              shiny::selectizeInput(
                inputId = "selected_metric",
                label = "Metric:",
                choices = NULL, # will update this reactively in server.R
                multiple = FALSE
              )
            ),

            # select a month (conditional)
            shiny::conditionalPanel(
              condition = "input.place_tabs == 'funnel_plot' || input.place_tabs == 'submission_view'",
              shiny::selectizeInput(
                inputId = "selected_month",
                label = "Month:",
                choices = NULL, # will update this reactively in server.R
                multiple = FALSE
              )
            ),

            # spaghetti plot-related switches
            shiny::conditionalPanel(
              condition = "input.place_tabs == 'spaghetti_plot'",
              bslib::input_switch(
                id = "show_matched_comparison",
                label = "Show matched comparison",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Display rates for a matched high-frailty population with similar age and deprivation characteristics. Intended as context rather than a counterfactual.",
                  options = list(trigger = "hover")
                ),
              bslib::input_switch(
                id = "show_similar_trajectories",
                label = "Show similar trajectories",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Display Places whose trends over time are most similar to the selected Place.",
                  options = list(trigger = "hover")
                ),
              bslib::input_switch(
                id = "show_places",
                label = "Show all Places",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Display all participating Places as faint background trajectories.",
                  options = list(trigger = "hover")
                ),
              bslib::input_switch(
                id = "show_engagement_month",
                label = "Show engagement period",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Highlight the period following the first month in which the Place reported actively engaging with its cohort.",
                  options = list(trigger = "hover")
                ),
              bslib::input_switch(
                id = "place_spaghetti_mean",
                label = "Show national mean",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Display the national population-weighted mean rate across all Places.",
                  options = list(trigger = "hover")
                ),
              bslib::input_switch(
                id = "place_spaghetti_median",
                label = "Show median and IQR",
                value = FALSE
              ) |>
                bslib::tooltip(
                  "Display the national median rate and the middle 50% of Place values.",
                  options = list(trigger = "hover")
                )
            ),

            # bookmark button
            shiny::bookmarkButton(label = "Bookmark", width = "100%"),

            # divider
            shiny::hr(),

            # show when the data was last updated
            mod_utils_last_updated_ui("place"),

            # add some branding
            shiny::tags$div(
              style = "text-align:center; padding: 10px 0;",
              shiny::tags$img(
                src = "logos/logo_black.svg",
                style = "max-width: 120px; height: auto"
              )
            )
          )
        ),

        # main ----
        bslib::card(
          # bslib::card_title(shiny::textOutput(outputId = "place_header")),
          shiny::div(
            id = "place_header_title",
            bslib::card_title(shiny::textOutput(outputId = "place_header")),
          ),
          bslib::navset_card_tab(
            id = "place_tabs",
            full_screen = TRUE,

            # overview table ----
            mod_place_overview_ui("place_overview"),

            # funnel plot ----
            mod_place_funnel_ui("place_funnel"),

            # spaghetti plot ---
            mod_place_spaghetti_ui("place_spaghetti"),

            # engagement table ----
            mod_place_engagement_ui("place_engagement"),

            # submission view table ----
            mod_place_submission_ui("place_submission"),

            # change / issues table ----
            mod_place_changelog_ui("place_changelog")
          )
        )
      )
    ),

    # tour ----
    bslib::nav_spacer(),
    bslib::nav_item(
      bslib::toolbar_input_button(
        id = "start_tour",
        label = "Take a tour",
        show_label = TRUE,
        icon = bsicons::bs_icon("question-circle"),
        tooltip = "Take a tour of the dashboard",
        class = "btn-primary"
      )
    )
  )
}
