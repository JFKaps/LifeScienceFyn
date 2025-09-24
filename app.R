##########################
# Life Science Fyn - App #
##########################

# Maintainer: @jfkaps

# R Studio version: RStudio-2025.09.0-387.exe


# Run the app ----
library(shiny)

# Source UI and server
source("ui.R")
source("server.R")
source("helpers.R")  # helper functions

# Run the app
shinyApp(ui = ui, server = server)