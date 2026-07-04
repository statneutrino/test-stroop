# ---------------------------
# Project: PSI Schools
# Task: Stroop App
# App Launch
# ---------------------------

options(shiny.error = function() traceback())
# options(shiny.launch.browser = TRUE)

# load UI and server definitions
source("ui.R")
source("server.R")

# combine app elements
shinyApp(ui = ui, server = server)
