library(shiny)
library(secondopinion)

so <- asNamespace("secondopinion")
options(shiny.maxRequestSize = getOption("secondopinion.largest_file", 50) * 1024^2)
# hosted/app.R sets this to run each analysis in an R process of its own.
run <- getOption("secondopinion.run", function(name, ...) get(name, so)(...))

# On the website, packages are loaded after the page opens. site/app.R sets this.
load_packages <- getOption("secondopinion.load")
if (is.null(load_packages)) {
  load_packages <- function(packages, session) NULL
  info <- engine_info()
  installed <- unique(info$engine[info$installed])
} else {
  installed <- so$engine_names()
}
cfa_installed <- getOption("secondopinion.cfa", Filter(so$cfa_installed, names(so$cfa_engines())))
efa_installed <- getOption("secondopinion.efa", Filter(so$efa_installed, names(so$efa_engines())))
irt_installed <- getOption("secondopinion.irt", Filter(so$irt_installed, names(so$irt_engines())))
kinds <- c("Alpha" = "alpha", "Omega" = "omega",
           "Categorical omega" = "categorical_omega", "Ordinal alpha" = "ordinal_alpha",
           "Omega hierarchical (needs subscales)" = "omega_hierarchical")

# The hosted version (hosted/app.R) sets this option to "server", and the
# private website (site/app.R) sets it to "browser".
on_server <- identical(getOption("secondopinion.where"), "server")
where_files_go <- if (on_server) {
  tagList(
    tags$p(class = "private", "Your file is sent to a server to be analyzed. This app doesn't keep it."),
    tags$p("Want to keep your data private, or not allowed to upload it? Use the ",
           tags$a(href = "https://www.okanbulut.com/secondopinion/", "private version", target = "_blank", .noWS = "after"),
           ", which runs on your own device. It can take 30 to 40 seconds to load at first, depending on your internet speed.")
  )
} else {
  tagList(
    tags$p(class = "private", "Your file stays on this device. Nothing is uploaded."),
    if (identical(getOption("secondopinion.where"), "browser")) {
      tags$p("In a hurry, and allowed to upload your data? The ",
             tags$a(href = "https://okanbulut-secondopinion.share.connect.posit.cloud/", "fast version", target = "_blank"),
             " sends your file to a server and gives results in a few seconds. It also has OpenMx.")
    }
  )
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

# The questions of the other analyses have their own names on the page, because
# the checklists share some questions.
question <- function(id, questions = so$checklist, prefix = "") {
  q <- questions[[id]]
  labels <- c(yes = "Yes", no = "No", not_sure = "Not sure", total = "One total score", subscales = "Subscales")
  radioButtons(paste0(prefix, id), q$question, stats::setNames(q$choices, labels[q$choices]), selected = character(0), inline = TRUE)
}

package_choices <- function(chosen_kinds, selected) {
  able <- vapply(so$engine_names(), function(e) {
    e %in% installed && any(vapply(chosen_kinds, function(k) so$can_run(e, k), NA))
  }, NA)
  package_boxes(able, selected, installed)
}

cfa_choices <- function(items_as, selected) {
  able <- vapply(names(so$cfa_engines()), function(e) {
    e %in% cfa_installed && items_as %in% so$cfa_allowed(e, "items_as")
  }, NA)
  package_boxes(able, selected, cfa_installed)
}

efa_choices <- function(items_as, selected) {
  able <- vapply(names(so$efa_engines()), function(e) e %in% efa_installed && so$efa_can(e, items_as), NA)
  package_boxes(able, selected, efa_installed)
}

irt_choices <- function(model, selected) {
  able <- vapply(names(so$irt_engines()), function(e) e %in% irt_installed && so$irt_can(e, model), NA)
  package_boxes(able, selected, irt_installed)
}

package_boxes <- function(able, selected, installed) {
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
    tags$p("Run one reliability analysis, factor analysis or item response model through several R packages. See whether they agree, and why when they don't."),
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
      step(3, "Choose the analysis",
           radioButtons("analysis", "What do you want to know?", c(
             "How reliable is the scale? (reliability)" = "reliability",
             "Which items go together? (exploratory factor analysis)" = "efa",
             "Do my groups of items fit the data? (confirmatory factor analysis)" = "cfa",
             "How hard is each item, and how well does it work? (item response theory)" = "irt"
           )),
           conditionalPanel(
             "input.analysis == 'reliability'",
             checkboxGroupInput("coefficient", "Coefficients", kinds, selected = "alpha"),
             checkboxInput("intervals", "Compare 95% confidence intervals for alpha and omega", TRUE),
             tags$p("You can group the items into subscales. Each one gets its own results and needs at least 3 items.")
           ),
           conditionalPanel(
             "input.analysis == 'cfa'",
             tags$p("Put each item in the factor you expect it to belong to. Factors may be related to each other."),
             # Only OpenMx can give a second opinion on lavaan here.
             if (all(c("lavaan", "OpenMx") %in% cfa_installed)) {
               radioButtons("items_as", "Treat the items as", c("Numbers" = "numbers", "Ordered categories" = "ordered"),
                            inline = TRUE)
             }
           ),
           conditionalPanel(
             "input.analysis == 'reliability' || input.analysis == 'cfa'",
             selectInput("n_subscales", "Number of subscales or factors", c("One" = "0", 2:8), selectize = FALSE),
             uiOutput("subscale_picker")
           ),
           conditionalPanel(
             "input.analysis == 'efa'",
             selectInput("n_factors", "Number of factors", 1:8, selected = 2, selectize = FALSE),
             actionButton("suggest", "Suggest a number", class = "quiet"),
             tags$div(id = "count_box", `aria-live` = "polite", uiOutput("count")),
             radioButtons("rotation", "Rotation", c(
               "Each package's own" = "own", "Oblimin in all (factors can be related)" = "oblimin",
               "Varimax in all (factors are kept unrelated)" = "varimax"
             )),
             radioButtons("efa_items_as", "Treat the items as", c("Numbers" = "numbers", "Ordered categories" = "ordered"),
                          inline = TRUE)
           ),
           conditionalPanel(
             "input.analysis == 'irt'",
             textInput("key", "Answer key, if the items are not scored yet", placeholder = "B, A, D, C"),
             tags$p("Give one right answer for each item, in the order of the list above. Leave this empty if the items are already scored as 0 and 1, or are ratings."),
             uiOutput("model_note"),
             radioButtons("model", "Model", c(
               "Rasch: right or wrong items that all count the same" = "Rasch",
               "2PL: right or wrong items, some better than others" = "2PL",
               "3PL: like the 2PL, with guessing" = "3PL",
               "GRM: ordered answers (graded response)" = "GRM",
               "PCM: ordered answers, every item counts the same (partial credit)" = "PCM",
               "GPCM: ordered answers, some items better than others (generalized partial credit)" = "GPCM"
             ), selected = "2PL")
           )),
      step(4, "Pick the packages",
           uiOutput("package_picker"),
           selectInput("tolerance", "Count results as the same when they are within",
                       c(".01" = "0.01", ".005" = "0.005", ".001" = "0.001", ".0001" = "0.0001"),
                       selectize = FALSE)),
      tags$div(class = "go", actionButton("compare", "Compare"),
               tags$span(class = "working", role = "status", if (on_server) "Working. Large files can take a minute." else "Working. This can take a minute in a browser."))
    ),
    uiOutput("problem"),
    conditionalPanel(
      "output.has_result",
      step(5, "Read the results", uiOutput("stale"), uiOutput("results"),
           conditionalPanel("output.shown == 'reliability'", tags$details(
             tags$summary("What each item adds"),
             tags$p("Shows each item's mean and item-rest correlation, and each result without that item. Every package runs again for every item, so this can take a while."),
             actionButton("show_items", "Show item statistics", class = "quiet"),
             uiOutput("items_table")
           ))),
      step(6, "Confirm a few things",
           tags$p("Your answers turn the first suggestion into a final one."),
           conditionalPanel("output.shown == 'reliability'", lapply(names(so$checklist), question)),
           conditionalPanel("output.shown == 'cfa'", lapply(names(so$cfa_checklist), question,
                                                            questions = so$cfa_checklist, prefix = "cfa_")),
           conditionalPanel("output.shown == 'efa'", lapply(names(so$efa_checklist), question,
                                                            questions = so$efa_checklist, prefix = "efa_")),
           conditionalPanel("output.shown == 'irt'", lapply(names(so$irt_checklist), question,
                                                            questions = so$irt_checklist, prefix = "irt_")),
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
  item_table <- reactiveVal()
  count <- reactiveVal()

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
  # The analysis the results on the page came from.
  kind <- function(x) if (inherits(x, "second_opinion_cfa")) "cfa" else if (inherits(x, "second_opinion_efa")) "efa"
    else if (inherits(x, "second_opinion_irt")) "irt" else "reliability"
  output$shown <- renderText(kind(result()))
  outputOptions(output, "shown", suspendWhenHidden = FALSE)
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "has_result", suspendWhenHidden = FALSE)

  output$file_note <- renderUI({
    req(data())
    tags$p(role = "status", sprintf("%s has %d rows and %d columns.", file_name(), nrow(data()), ncol(data())))
  })
  output$package_picker <- renderUI({
    before <- isolate(input$packages)
    if (input$analysis == "cfa") {
      now <- intersect(before, cfa_installed)
      return(cfa_choices(items_as(), if (length(now) > 1) now else cfa_installed))
    }
    if (input$analysis == "efa") {
      now <- intersect(before, efa_installed)
      return(efa_choices(input$efa_items_as, if (length(now) > 1) now
                         else intersect(c("psych", "factanal", "lavaan"), efa_installed)))
    }
    if (input$analysis == "irt") {
      able <- Filter(function(e) so$irt_can(e, input$model), irt_installed)
      now <- intersect(before, able)
      return(irt_choices(input$model, if (length(now) > 1) now else utils::head(able, 3)))
    }
    # Coming back from another analysis, where fewer packages are listed.
    if (length(intersect(before, installed)) < 2) before <- NULL
    if (is.null(before)) before <- intersect(c("psych", "semTools", "coefficientalpha"), installed)
    package_choices(input$coefficient, before)
  })
  output$problem <- renderUI(if (!is.null(problem())) tags$p(class = "problem", role = "alert", problem()))

  items_as <- reactive(if (is.null(input$items_as)) "numbers" else input$items_as)
  word <- reactive(if (input$analysis == "cfa") "Factor" else "Subscale")

  # One menu for each item. Its name uses the column number, because item names
  # can hold any character.
  menu_name <- function(item) paste0("subscale_", match(item, names(data())))
  output$subscale_picker <- renderUI({
    n <- as.integer(input$n_subscales)
    if (!length(n) || n < 2) return()
    choices <- c("None" = "0", stats::setNames(seq_len(n), paste(word(), seq_len(n))))
    tags$div(class = "menus", lapply(input$items, function(item) {
      before <- isolate(input[[menu_name(item)]])
      selectInput(menu_name(item), item, choices, selectize = FALSE,
                  selected = if (isTRUE(before %in% choices)) before else "0")
    }))
  })
  outputOptions(output, "subscale_picker", suspendWhenHidden = FALSE)
  subscales <- reactive({
    n <- as.integer(input$n_subscales)
    if (!length(n) || n < 2) return()
    chosen <- vapply(input$items, function(item) {
      v <- input[[menu_name(item)]]
      if (is.null(v)) "0" else v
    }, "")
    stats::setNames(lapply(seq_len(n), function(i) input$items[chosen == i]), paste(word(), seq_len(n)))
  })

  # Answers can be split by commas, semicolons or spaces, or run together as in BADC.
  answer_key <- reactive({
    key <- trimws(if (is.null(input$key)) "" else input$key)
    if (!nzchar(key)) return()
    parts <- strsplit(key, "[,;[:space:]]+")[[1]]
    if (length(parts) == 1 && nchar(key) == length(input$items)) strsplit(key, "")[[1]] else parts
  })
  # The first guess from the data. It changes the choice only when the guess changes.
  guess <- reactive({
    if (!identical(input$analysis, "irt") || length(input$items) < 3) return()
    tryCatch(suppressWarnings({
      d <- if (is.null(answer_key())) data() else so$score_answers(data(), input$items, answer_key())
      p <- prepare_data(d, input$items)
      list(model = so$guess_model(p), binary = so$is_binary(p), people = p$n_used)
    }), error = function(e) NULL)
  })
  observeEvent(guess(), updateRadioButtons(session, "model", selected = guess()$model))
  output$model_note <- renderUI({
    g <- req(guess())
    tags$p(role = "status", paste0(
      "First suggestion: ", g$model, ". These items have ", if (g$binary) "two" else "more than two", " different answers, and ",
      g$people, " people answered them all."
    ))
  })

  settings <- reactive(list(
    file_name(), input$items, input$reverse, input$low, input$high, input$coefficient, input$packages, input$tolerance,
    input$intervals, subscales(), input$analysis, items_as(), input$n_factors, input$rotation, input$efa_items_as,
    input$key, input$model
  ))

  observeEvent(input$compare, {
    problem(NULL)
    found <- character()
    range <- c(blank(input$low), blank(input$high))
    x <- tryCatch(withCallingHandlers(
      {
        if (length(input$items) < 3) stop("Choose at least 3 items.")
        if (input$analysis == "reliability" && !length(input$coefficient)) stop("Choose at least one coefficient.")
        if (sum(is.na(range)) == 1) stop("Fill in both the lowest and the highest possible answer, or neither.")
        if (input$analysis == "cfa") {
          factors <- subscales()
          if (is.null(factors)) factors <- list(`Factor 1` = input$items)
          if (length(left <- setdiff(input$items, unlist(factors)))) {
            stop("Put every item in a factor, or clear it in step 2. Still without a factor: ", so$list_names(left), ".")
          }
          load_packages(as.character(input$packages), session)
          run("second_opinion_cfa",
            data(), factors, as.character(input$packages), items_as(), reverse = input$reverse,
            range = if (!anyNA(range)) range, tolerance = as.numeric(input$tolerance)
          )
        } else if (input$analysis == "efa") {
          packages <- as.character(input$packages)
          load_packages(unique(unlist(lapply(so$efa_engines()[packages], `[[`, "needs"))), session)
          run("second_opinion_efa",
            data(), input$items, as.integer(input$n_factors), packages,
            rotation = if (input$rotation != "own") input$rotation, items_as = input$efa_items_as,
            reverse = input$reverse, range = if (!anyNA(range)) range, tolerance = as.numeric(input$tolerance)
          )
        } else if (input$analysis == "irt") {
          load_packages(as.character(input$packages), session)
          run("second_opinion_irt",
            data(), input$items, input$model, as.character(input$packages), key = answer_key(),
            reverse = input$reverse, range = if (!anyNA(range)) range, tolerance = as.numeric(input$tolerance)
          )
        } else {
          # The advice may use any of the packages, not only the chosen ones.
          load_packages(unique(unlist(lapply(so$engine_names(), so$engine_packages))), session)
          run("second_opinion",
            data(), input$items, input$coefficient, as.character(input$packages), reverse = input$reverse,
            range = if (!anyNA(range)) range, tolerance = as.numeric(input$tolerance),
            subscales = subscales(), intervals = input$intervals
          )
        }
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
    for (id in names(so$cfa_checklist)) updateRadioButtons(session, paste0("cfa_", id), selected = character(0))
    for (id in names(so$efa_checklist)) updateRadioButtons(session, paste0("efa_", id), selected = character(0))
    for (id in names(so$irt_checklist)) updateRadioButtons(session, paste0("irt_", id), selected = character(0))
    item_table(NULL)
    result(x)
    if (!is.null(x)) session$sendCustomMessage("show_results", TRUE)
  })

  observeEvent(input$suggest, {
    problem(NULL)
    count(tryCatch({
      if (length(input$items) < 4) stop("Choose at least 4 items to get a suggestion.")
      load_packages(c("psych", "GPArotation", "EFAtools"), session)
      suppressWarnings(run("suggest_factors", data(), input$items, input$reverse))
    }, error = function(e) {
      problem(conditionMessage(e))
      NULL
    }))
    n <- if (!is.null(count())) count()$factors
    if (length(n) && !is.na(n) && n %in% 1:8) updateSelectInput(session, "n_factors", selected = as.character(n))
  })
  observeEvent(list(data(), input$items, input$reverse), count(NULL), ignoreNULL = FALSE)
  output$count <- renderUI(html(so$html_count(req(count()))))

  observeEvent(input$show_items, item_table(run("item_statistics", req(result()))))

  answered <- reactive({
    req(result())
    ids <- names(so$checklist_of(result()))
    prefix <- c(reliability = "", cfa = "cfa_", efa = "efa_", irt = "irt_")[[kind(result())]]
    answers <- lapply(stats::setNames(ids, ids), function(id) input[[paste0(prefix, id)]])
    answers <- Filter(function(v) length(v) == 1 && nzchar(v), answers)
    if (!length(answers)) return(result())
    # Only the reliability advice runs packages again.
    if (kind(result()) == "reliability") run("update_advice", result(), answers) else so$update_advice(result(), answers)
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
  output$items_table <- renderUI(html(so$html_items(req(item_table()))))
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
