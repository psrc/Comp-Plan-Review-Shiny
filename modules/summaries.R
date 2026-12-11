# modules/summaries.R - Summaries tab module

# UI function for the Summaries module
summariesUI <- function(id) {
  ns <- NS(id)

  page_fluid(
    h2("Summaries"),
    textOutput(ns("placeholder"))
  )
}

# Server function for the Summaries module
# plan_year: reactive returning the plan year (batch) chosen in the navbar
summariesServer <- function(id, plan_year) {
  moduleServer(id, function(input, output, session) {
    # Server logic for Summaries tab will go here
    output$placeholder <- renderText({
      paste("Summaries for the", plan_year(), "plans will go here.")
    })
  })
}
