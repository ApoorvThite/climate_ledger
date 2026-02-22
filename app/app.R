# app/app.R
# Shiny application entry point.
#
# Launch from the project root:
#   shiny::runApp("app")
# or:
#   Rscript -e "shiny::runApp('app', launch.browser = TRUE)"

# Ensure here() resolves from the project root, not app/
if (basename(getwd()) == "app") setwd("..")

source("app/global.R")
source("app/ui.R")
source("app/server.R")

shiny::shinyApp(ui = ui, server = server)
