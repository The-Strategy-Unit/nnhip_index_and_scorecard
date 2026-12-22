# run a report showing updates
quarto::quarto_render(
  input = here::here("outputs", "index_summary", "index_report_eq5d.qmd")
)

quarto::quarto_render(
  input = here::here("outputs", "index_summary", "index_report_healthconf.qmd")
)
