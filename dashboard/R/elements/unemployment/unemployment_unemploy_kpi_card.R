## TOTAL UNEMPLOYED KPI UI ## -----
unemployment_unemploy_kpi_card_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("card"))     # this renders the KPI card UI
  )
}

## TOTAL UNEMPLOYED KPI SERVER ## -----
unemployment_unemploy_kpi_card_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    output$card <- build_kpi_card(
      id              = session$ns("employ"),
      title           = "Total Unemployed",
      schema          = "ons",
      table           = "a01__economic_activity_by_age",
      filter_col      = "dataset_identifier_code",
      filter_value    = "MGSC",
      additional_info = "Aged 16+, seasonally adjusted",
      publish_marker = "public",
      parse_mode      = "MMM-MMM YYYY",
      good_if_increase = FALSE,
      format_headline = govuk_format_millions_10k,
      format_delta    = function(x) govuk_format_number_signed(x, digits = -3),
      delta_rows_back = c(2, 4, 13), 
      delta_labels = c("on previous month", "on previous quarter", "on previous year")
    )
  })
}
