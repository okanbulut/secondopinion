#' Open the website on your own computer
#'
#' Starts the same app as the Second Opinion website. Your data stay on this
#' computer.
#'
#' @param ... Passed to [shiny::runApp()], such as `launch.browser = FALSE`.
#' @return Nothing. The app runs until you stop it.
#' @examplesIf interactive()
#' run_app()
#' @export
run_app <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The app needs the shiny package. Install it first.", call. = FALSE)
  }
  shiny::runApp(system.file("app", package = "secondopinion"), ...)
}
