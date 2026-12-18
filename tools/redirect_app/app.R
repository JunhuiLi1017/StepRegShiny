# Redirect app deployed as https://junhuili1017.shinyapps.io/StepReg/
# The StepReg app is maintained as StepRegShiny; this app only sends visitors
# of the old address there. Deploy with:
#   rsconnect::deployApp("tools/redirect_app", appName = "StepReg",
#                        account = "junhuili1017", forceUpdate = TRUE)
library(shiny)

target <- "https://junhuili1017.shinyapps.io/StepRegShiny/"

ui <- fluidPage(
  tags$head(
    tags$meta(`http-equiv` = "refresh", content = paste0("0; url=", target)),
    tags$script(HTML(sprintf("window.top.location.href = '%s';", target)))
  ),
  tags$p("The StepReg app has moved to ", tags$a(href = target, target))
)

server <- function(input, output, session) {}

shinyApp(ui, server)
