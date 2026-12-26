# Starts the app inside a browser. build.R packs the installed secondopinion
# package next to this file, because it is not in the browser's R library.
if (FALSE) {
  # Named here so that shinylive puts them in the site.
  library(shiny); library(psych); library(GPArotation); library(ltm); library(lavaan)
  library(semTools); library(MBESS); library(rsem); library(coefficientalpha)
  library(haven); library(readr) # the browser build of haven still needs readr
}
lib <- file.path(tempdir(), "lib")
utils::untar("secondopinion.tar.gz", exdir = lib, tar = "internal")
.libPaths(c(lib, .libPaths()))
# The name is in a variable because shinylive would otherwise see it and ask the
# online R library for a package that isn't there.
packed <- "secondopinion"
source(system.file("app", "app.R", package = packed))$value
