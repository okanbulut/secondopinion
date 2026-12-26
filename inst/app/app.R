library(shiny)
library(secondopinion)

so <- asNamespace("secondopinion")
options(shiny.maxRequestSize = 50 * 1024^2)

# On the website, packages are loaded after the page opens. site/app.R sets this.
load_packages <- getOption("secondopinion.load")
if (is.null(load_packages)) {
  load_packages <- function(packages, session) NULL
  info <- engine_info()
  installed <- unique(info$engine[info$installed])
} else {
  installed <- so$engine_names()
}
kinds <- c("Alpha" = "alpha", "Omega" = "omega",
           "Categorical omega" = "categorical_omega", "Ordinal alpha" = "ordinal_alpha")

# The hosted version (hosted/app.R) sets this option to "server".
where_files_go <- if (identical(getOption("secondopinion.where"), "server")) {
  tagList(
    tags$p(class = "private", "Your file is sent to a server to be analyzed. This app doesn't keep it."),
    tags$p("Want to keep your data private, or not allowed to upload it? Use the ",
           tags$a(href = "https://www.okanbulut.com/secondopinion/", "private version", .noWS = "after"),
           ", which runs on your own device. It can take 30 to 40 seconds to load at first, depending on your internet speed.")
  )
} else {
  tags$p(class = "private", "Your file stays on this device. Nothing is uploaded.")
}

step <- function(number, title, ...) {
  tags$section(class = "step", tags$h2(tags$span(class = "number", number), title), ...)
}

# Leaves out the attribute that stops downloads in some browsers when the app
# runs without a server.
save_button <- function(id, label) {
  b <- downloadButton(id, label, icon = NULL)
  b$attribs$download <- NULL
  b
}

question <- function(id) {
  q <- so$checklist[[id]]
  labels <- c(yes = "Yes", no = "No", not_sure = "Not sure", total = "One total score", subscales = "Subscales")
  radioButtons(id, q$question, stats::setNames(q$choices, labels[q$choices]), selected = character(0), inline = TRUE)
}

package_choices <- function(chosen_kinds, selected) {
  able <- vapply(so$engine_names(), function(e) {
    e %in% installed && any(vapply(chosen_kinds, function(k) so$can_run(e, k), NA))
  }, NA)
  selected <- intersect(selected, names(able)[able])
  tags$div(
    id = "packages", class = "form-group shiny-input-checkboxgroup shiny-input-container",
    role = "group", `aria-labelledby` = "packages-label",
    tags$label(class = "control-label", id = "packages-label", "Two or three packages"),
    tags$div(class = "shiny-options-group", lapply(names(able), function(e) {
      why <- if (!e %in% installed) "not installed" else if (!able[[e]]) "can't compute this"
      tags$div(class = "checkbox", tags$label(
        class = if (!able[[e]]) "off",
        tags$input(type = "checkbox", name = "packages", value = e,
                   checked = if (e %in% selected) NA, disabled = if (!able[[e]]) NA),
        tags$span(e, if (!is.null(why)) tags$small(why))
      ))
    }))
  )
}

# Plain HTML without Bootstrap, so style.css is the only styling.
ui <- tags$html(
  lang = "en",
  tags$head(
    tags$title("Second Opinion"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "style.css"),
    tags$script(src = "app.js")
  ),
  tags$body(tags$header(
    tags$img(src = "logo.svg", alt = "", class = "logo"),
    tags$h1("Second Opinion"),
    tags$p("Run one reliability analysis through several R packages. See whether they agree, and why when they don't."),
    where_files_go
  ),
  tags$main(
    step(1, "Choose your data",
         fileInput("file", "CSV or SPSS file", accept = c(".csv", ".sav"), buttonLabel = "Choose file",
                   placeholder = "No file chosen"),
         actionButton("example", "Try it with made-up data", class = "quiet"),
         uiOutput("file_note")),
    conditionalPanel(
      "output.has_data",
      step(2, "Pick the items",
           checkboxGroupInput("items", "Items in the scale"),
           tags$div(class = "buttons", actionButton("all_items", "Select all", class = "quiet"),
                    actionButton("no_items", "Clear", class = "quiet")),
           checkboxGroupInput("reverse", "Reverse-worded items"),
           tags$details(
             tags$summary("Set the lowest and highest possible answers"),
             tags$p("Fill these in if some options were never chosen."),
             tags$div(class = "pair", numericInput("low", "Lowest", NULL), numericInput("high", "Highest", NULL))
           )),
      step(3, "Choose what to compute",
           checkboxGroupInput("coefficient", "Coefficients", kinds, selected = "alpha")),
      step(4, "Pick the packages",
           uiOutput("package_picker"),
           selectInput("tolerance", "Count results as the same when they are within",
                       c(".01" = "0.01", ".005" = "0.005", ".001" = "0.001", ".0001" = "0.0001"),
                       selectize = FALSE)),
      tags$div(class = "go", actionButton("compare", "Compare"),
               tags$span(class = "working", role = "status", "Working. This can take a minute in a browser."))
    ),
    uiOutput("problem"),
    conditionalPanel(
      "output.has_result",
      step(5, "Read the results", uiOutput("stale"), uiOutput("results")),
      step(6, "Confirm a few things",
           tags$p("Your answers turn the first suggestion into a final one."),
           lapply(names(so$checklist), question),
           uiOutput("advice")),
      tags$section(
        class = "step", tags$h2("Take it with you"),
        tags$h3("Sentence for your paper"), uiOutput("sentence"),
        tags$div(class = "buttons", save_button("report", "Download report"), save_button("code", "Download R code")),
        tags$details(tags$summary("Show the R code"), verbatimTextOutput("code_text"))
      ),
      uiOutput("versions")
    )
  ))
)

# An empty number box gives NULL at first and NA after it is cleared.
blank <- function(v) if (is.null(v)) NA else v

server <- function(input, output, session) {
  data <- reactiveVal()
  file_name <- reactiveVal("mydata.csv")
  problem <- reactiveVal()
  warnings <- reactiveVal()
  result <- reactiveVal()
  used <- reactiveVal()

  load <- function(path, name) {
    problem(NULL)
    result(NULL)
    if (grepl("\\.sav$", name, ignore.case = TRUE)) {
      tryCatch(load_packages(c("haven", "readr"), session), error = function(e) problem(conditionMessage(e)))
    }
    d <- tryCatch(read_data(path), error = function(e) {
      problem(conditionMessage(e))
      NULL
    })
    data(d)
    file_name(name)
    if (is.null(d)) return()
    # Likely items: numbers with a few different values.
    likely <- names(d)[vapply(d, function(v) is.numeric(v) && length(unique(v[!is.na(v)])) %in% 2:11, NA)]
    updateCheckboxGroupInput(session, "items", choices = names(d), selected = likely)
  }
  observeEvent(input$file, load(input$file$datapath, input$file$name))
  observeEvent(input$example, load(system.file("extdata", "example.csv", package = "secondopinion"), "example.csv"))
  observeEvent(input$all_items, updateCheckboxGroupInput(session, "items", selected = names(data())))
  observeEvent(input$no_items, updateCheckboxGroupInput(session, "items", selected = character(0)))
  observeEvent(input$items, ignoreNULL = FALSE, {
    updateCheckboxGroupInput(session, "reverse", choices = as.character(input$items),
                             selected = intersect(input$reverse, input$items))
  })

  output$has_data <- reactive(!is.null(data()))
  output$has_result <- reactive(!is.null(result()))
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "has_result", suspendWhenHidden = FALSE)

  output$file_note <- renderUI({
    req(data())
    tags$p(role = "status", sprintf("%s has %d rows and %d columns.", file_name(), nrow(data()), ncol(data())))
  })
  output$package_picker <- renderUI({
    before <- isolate(input$packages)
    if (is.null(before)) before <- intersect(c("psych", "semTools", "coefficientalpha"), installed)
    package_choices(input$coefficient, before)
  })
  output$problem <- renderUI(if (!is.null(problem())) tags$p(class = "problem", role = "alert", problem()))

  settings <- reactive(list(
    file_name(), input$items, input$reverse, input$low, input$high, input$coefficient, input$packages, input$tolerance
  ))

  observeEvent(input$compare, {
    problem(NULL)
    found <- character()
    range <- c(blank(input$low), blank(input$high))
    x <- tryCatch(withCallingHandlers(
      {
        if (length(input$items) < 3) stop("Choose at least 3 items.")
        if (!length(input$coefficient)) stop("Choose at least one coefficient.")
        if (sum(is.na(range)) == 1) stop("Fill in both the lowest and the highest possible answer, or neither.")
        # The advice may use any of the packages, not only the chosen ones.
        load_packages(unique(unlist(lapply(so$engine_names(), so$engine_packages))), session)
        second_opinion(
          data(), input$items, input$coefficient, as.character(input$packages), reverse = input$reverse,
          range = if (!anyNA(range)) range, tolerance = as.numeric(input$tolerance)
        )
      },
      warning = function(w) {
        found <<- unique(c(found, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ), error = function(e) {
      problem(conditionMessage(e))
      NULL
    })
    warnings(found)
    used(settings())
    for (id in names(so$checklist)) updateRadioButtons(session, id, selected = character(0))
    result(x)
    if (!is.null(x)) session$sendCustomMessage("show_results", TRUE)
  })

  answered <- reactive({
    req(result())
    answers <- Filter(function(v) length(v) == 1 && nzchar(v),
                      stats::setNames(lapply(names(so$checklist), function(id) input[[id]]), names(so$checklist)))
    so$update_advice(result(), answers)
  })

  html <- function(lines) HTML(paste(lines, collapse = "\n"))
  output$stale <- renderUI({
    req(result())
    if (!identical(settings(), used())) {
      tags$p(class = "problem", role = "status", "You changed something above. Compare again to update these results.")
    }
  })
  output$results <- renderUI({
    req(result())
    html(c(so$html_p(warnings(), "problem"), so$html_results(result())))
  })
  output$advice <- renderUI(html(so$html_advice(answered()$advice)))
  output$sentence <- renderUI(tags$p(class = "sentence", report_sentence(answered())))
  output$code_text <- renderText(report_code(answered(), file_name()))
  output$versions <- renderUI(html(so$html_versions(req(result()))))
  output$report <- downloadHandler("second-opinion-report.html", function(path) {
    report_html(answered(), path, file_name())
  }, contentType = "text/html")
  output$code <- downloadHandler("second-opinion.R", function(path) {
    writeLines(report_code(answered(), file_name()), path)
  }, contentType = "text/plain")
}

shinyApp(ui, server)
