library(shiny)
# Named here so that shinylive puts them in the site.
if (FALSE) {
  library(psych); library(GPArotation); library(ltm); library(lavaan)
  library(semTools); library(coefficientalpha); library(rsem); library(MBESS); library(haven)
  library(readr) # the browser build of haven still needs it
}
source("calls.R")
ui <- fluidPage(h1("Browser test"), verbatimTextOutput("results"))
server <- function(input, output, session) {
  output$results <- renderText({
    out <- run_calls(read.csv("d5.csv"), read.csv("d4.csv"))
    paste(c("START", R.version.string, paste(names(out), collapse = "\t"),
            do.call(paste, c(out, sep = "\t")), "DONE"), collapse = "\n")
  })
}
shinyApp(ui, server)
