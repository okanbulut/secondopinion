# The fast version of the website, for a server such as Posit Connect Cloud.
# It runs the same app as the private version, but R runs on the server.
if (FALSE) {
  # Named here so that rsconnect lists them in manifest.json.
  library(psych); library(GPArotation); library(ltm); library(lavaan); library(semTools)
  library(MBESS); library(rsem); library(coefficientalpha); library(haven); library(callr)
  library(sem); library(OpenMx); library(EFAtools); library(mirt); library(TAM); library(eRm)
}
library(shiny)
library(secondopinion)

# The packages take a lot of memory once they are loaded. So each analysis runs
# in an R process of its own, which gives its memory back when it is done.
options(secondopinion.run = function(name, ...) {
  done <- tryCatch(callr::r(function(name, args) {
    # psych would start extra copies of R.
    options(mc.cores = 1)
    warnings <- character()
    value <- tryCatch(
      withCallingHandlers(do.call(get(name, asNamespace("secondopinion")), args), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
      error = function(e) structure(list(message = conditionMessage(e)), class = "stopped")
    )
    list(value = value, warnings = warnings)
  }, list(name, list(...))), error = function(e) {
    stop("The server could not finish this analysis. Try fewer packages or a smaller file.", call. = FALSE)
  })
  for (w in done$warnings) warning(w, call. = FALSE)
  if (inherits(done$value, "stopped")) stop(done$value$message, call. = FALSE)
  done$value
})
# In megabytes.
options(secondopinion.largest_file = 10)
# Makes the page say that files are sent to a server.
options(secondopinion.where = "server")
shinyAppDir(system.file("app", package = "secondopinion"))
