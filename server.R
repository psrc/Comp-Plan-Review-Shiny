# server.R - Server logic

function(input, output, session) {
  # App-wide plan year (batch), newest first so it defaults to the latest batch
  updateSelectInput(session, "plan_year", choices = get_plan_years())
  plan_year <- reactive({
    req(input$plan_year)
    as.integer(input$plan_year)
  })

  # Call module servers
  organizationsServer("organizations", plan_year)
  summariesServer("summaries", plan_year)

  # Handles the standalone Material Detail page (?view=material&...). Harmless
  # no-op when that page's UI/inputs aren't present, e.g. on the main app.
  materialDetailServer(input, output, session)
}
