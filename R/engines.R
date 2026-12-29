# The shared format for every connector.
#
# A connector is a function(coefficient, settings, groups) that returns the R code for
# one call, as a list of unevaluated lines. The last line gives the estimate.
# run_engine() runs those same lines, so the code shown to users is always the
# code that produced the number.

engines <- function() {
  list(
    psych = list(needs = c("psych", "GPArotation"), code = code_psych),
    semTools = list(needs = c("semTools", "lavaan"), code = code_semtools),
    MBESS = list(needs = c("MBESS", "lavaan"), code = code_mbess),
    ltm = list(needs = "ltm", code = code_ltm),
    coefficientalpha = list(needs = c("coefficientalpha", "rsem", "lavaan"), code = code_coefficientalpha)
  )
}

engine_names <- function() names(engines())
engine_packages <- function(engine) engines()[[engine]]$needs

engine_installed <- function(engine) {
  all(on_computer(engine_packages(engine)))
}

# Looks for packages without loading them, because loading all of them takes a
# lot of memory.
on_computer <- function(packages) vapply(packages, function(p) nzchar(system.file(package = p)), NA)

engine_version <- function(engine) {
  if (!nzchar(system.file(package = engine))) return(NA_character_)
  as.character(utils::packageVersion(engine))
}

settings_table <- function() {
  utils::read.csv(system.file("settings", "settings.csv", package = "secondopinion"),
                  colClasses = "character")
}

engine_settings <- function(engine, coefficient) {
  s <- settings_table()
  s[s$engine == engine & s$coefficient == coefficient, ]
}

engine_coefficients <- function(engine) {
  s <- settings_table()
  unique(s$coefficient[s$engine == engine])
}

check_engine <- function(engine) {
  if (!engine %in% engine_names()) {
    stop("Second Opinion does not cover the package ", engine, ". Choose from ",
         list_names(engine_names()), ".", call. = FALSE)
  }
}

#' List the packages Second Opinion can compare
#'
#' @return A data frame with one row per package and coefficient. It shows
#'   whether the package is installed, its version and the version we tested.
#' @examples
#' engine_info()
#' @export
engine_info <- function() {
  s <- unique(settings_table()[c("engine", "coefficient", "tested_version")])
  data.frame(
    engine = s$engine, coefficient = s$coefficient,
    installed = vapply(s$engine, engine_installed, NA, USE.NAMES = FALSE),
    version = vapply(s$engine, engine_version, "", USE.NAMES = FALSE),
    tested_version = s$tested_version
  )
}

new_result <- function(engine, coefficient, definition, estimate, settings, version, n,
                       status, message, call) {
  structure(list(
    engine = engine, coefficient = coefficient, definition = definition, estimate = estimate,
    settings = settings, version = version, n = n, status = status, message = message, call = call
  ), class = "so_result")
}

#' Run one package
#'
#' @param engine Name of the package, such as `"psych"`.
#' @param coefficient `"alpha"`, `"omega"` or `"omega_hierarchical"` (psych and
#'   semTools).
#' @param data A data frame that holds only the items, with no missing values,
#'   such as `prepare_data(...)$items`.
#' @param settings A named list of settings to change from the package's own
#'   defaults, such as `list(items_as = "ordered")`.
#' @param groups For omega hierarchical, a list with the item numbers of each
#'   subscale. semTools needs it.
#' @return A list of class `so_result`. If the package can't give an answer,
#'   `status` is `"no_result"` and `message` says why.
#' @examplesIf requireNamespace("ltm", quietly = TRUE)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' run_engine("ltm", "alpha", d)$estimate
#' @export
run_engine <- function(engine, coefficient, data, settings = list(), groups = NULL) {
  check_engine(engine)
  allowed <- engine_settings(engine, coefficient)
  if (!nrow(allowed)) stop(engine, " has no ", coefficient, ".", call. = FALSE)
  settings <- merge_settings(settings, allowed, engine)
  if (identical(settings$group_items, "given") && is.null(groups)) {
    stop(engine, " needs to know which items belong to each subscale. Give `groups`.", call. = FALSE)
  }
  missing <- Filter(function(p) !requireNamespace(p, quietly = TRUE), engine_packages(engine))
  definition <- definition_of(coefficient, settings)
  lines <- engines()[[engine]]$code(coefficient, settings, groups)
  done <- if (length(missing)) {
    list(value = NA_real_, message = paste0("Install ", list_names(missing), " to use this package."))
  } else {
    names(data) <- paste0("item", seq_along(data))
    evaluate_lines(lines, data)
  }
  ok <- is.finite(done$value)
  new_result(engine, coefficient, definition, if (ok) done$value else NA_real_, settings,
             engine_version(engine), nrow(data), if (ok) "ok" else "no_result", done$message,
             lines_text(lines))
}

lines_text <- function(lines) {
  paste(vapply(lines, function(l) paste(deparse(l, width.cutoff = 100), collapse = "\n"), ""), collapse = "\n")
}

merge_settings <- function(settings, allowed, engine) {
  all <- as.list(stats::setNames(allowed$default, allowed$setting))
  unknown <- setdiff(names(settings), names(all))
  if (length(unknown)) stop(engine, " has no setting called ", list_names(unknown), ".", call. = FALSE)
  for (n in names(settings)) {
    value <- as.character(settings[[n]])
    choices <- strsplit(allowed$allowed[allowed$setting == n], "|", fixed = TRUE)[[1]]
    if (!value %in% choices) {
      stop(engine, " can't use ", value, " for ", n, ". It allows: ", list_names(choices), ".", call. = FALSE)
    }
    all[[n]] <- value
  }
  # These two describe models for items treated as numbers.
  if (all$items_as == "ordered") all[c("variance", "estimator")] <- NULL
  all
}

definition_of <- function(coefficient, settings) {
  ordered <- settings$items_as == "ordered"
  if (coefficient == "alpha") return(if (ordered) "alpha_ordinal" else "alpha")
  if (coefficient == "omega_hierarchical") return(coefficient)
  if (ordered) return("omega_categorical")
  if (settings$group_factors == "1") "omega_one_factor" else "omega_total_group_factors"
}

# Runs the lines and returns the estimate, or NA with the reason. An interval
# has two numbers. With size = NULL, the last value is returned as it is.
evaluate_lines <- function(lines, items, size = 1) {
  restore <- keep_random_state()
  on.exit(restore())
  # Packages attached by the lines, such as lavaan for MBESS, are detached again.
  attached <- search()
  on.exit(for (p in setdiff(search(), attached)) detach(p, character.only = TRUE), add = TRUE)
  warnings <- character()
  env <- new.env(parent = baseenv())
  env$items <- items
  nothing <- if (!is.null(size)) rep(NA_real_, size)
  value <- nothing
  message <- ""
  utils::capture.output(tryCatch(
    withCallingHandlers(
      for (l in lines) value <- eval(l, env),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) {
      value <<- nothing
      message <<- conditionMessage(e)
    }
  ))
  if (!is.null(size)) {
    value <- suppressWarnings(as.numeric(value))
    if (length(value) != size) value <- nothing
  }
  failed <- grepl("not converge|no convergence|did not converge|solution has NOT been found", warnings)
  if (any(failed)) value <- nothing
  if (!nzchar(message)) message <- clean_text(unique(warnings))
  if ((is.null(value) || !is.null(size) && !all(is.finite(value))) && !nzchar(message)) message <- "The package gave no number."
  list(value = value, message = clean_text(message))
}

clean_text <- function(x) trimws(gsub("[[:space:]]+", " ", paste(x, collapse = " ")))

# Shared line: standardizing the items first works the same way in every package.
standardize_line <- function(settings, by_default = "raw") {
  if (settings$scores == "standardized" && by_default == "raw") {
    list(quote(items <- as.data.frame(scale(items))))
  }
}
