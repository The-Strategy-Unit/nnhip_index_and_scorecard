# --- Data information -----------------------------------------------------------

# ui ----
mod_national_information_ui <- function(id) {
  # set up namespacing
  # ns <- shiny::NS(id)

  # define the UI
  bslib::nav_panel(
    value = "data_information",
    title = shiny::span(
      bsicons::bs_icon("info-square"),
      "Caveat"
    ) |>
      bslib::tooltip(
        "Guidance on interpreting national dashboard results.",
        options = list(trigger = "hover")
      ),
    bslib::card_body(
      shiny::includeMarkdown("descriptions/national_information.md"),
      fill = TRUE
    )
  )
}
