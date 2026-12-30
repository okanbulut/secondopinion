# Puts together the folder that Posit Connect Cloud publishes.
#
# Connect Cloud builds some packages from source, and runs out of memory doing
# so. The folder "lib" holds those packages ready-made instead. Only shiny and
# what it needs is left for Connect Cloud to install. This must run on the same
# system as Connect Cloud: Ubuntu 22.04 with the R version in hosted.yaml.
#
# Usage: Rscript hosted/bundle.R <folder to publish> <folder for shiny, to test with>
to <- commandArgs(TRUE)
analysis <- c("secondopinion", "psych", "GPArotation", "ltm", "lavaan", "semTools", "MBESS", "rsem",
              "coefficientalpha", "haven", "sem", "OpenMx", "EFAtools", "mirt", "TAM", "eRm", "callr")
have <- installed.packages()
base <- rownames(have)[have[, "Priority"] %in% "base"]
with_needs <- function(packages) {
  needs <- tools::package_dependencies(packages, have, c("Depends", "Imports"), recursive = TRUE)
  setdiff(unique(c(packages, unlist(needs))), base)
}
from_posit <- with_needs("shiny")
ready_made <- setdiff(with_needs(analysis), from_posit)
missing <- setdiff(c(from_posit, ready_made), rownames(have))
if (length(missing)) stop("Install these first: ", toString(missing))

copy <- function(packages, folder) {
  dir.create(folder, recursive = TRUE)
  stopifnot(file.copy(find.package(packages), folder, recursive = TRUE))
}
lib <- file.path(to[1], "lib")
copy(ready_made, lib)
copy(from_posit, to[2])
# Not needed to run the app.
unlink(file.path(lib, rep(ready_made, each = 7), c("help", "html", "doc", "demo", "tests", "include", "tinytest")), recursive = TRUE)
code <- list.files(lib, "\\.so(\\.[0-9.]+)?$", recursive = TRUE, full.names = TRUE)
stopifnot(system2("strip", c("--strip-debug", shQuote(code))) == 0)
file.copy(c("hosted/app.R", "hosted/README.md"), to[1])

# The list of packages for Connect Cloud, made from an app that only uses shiny.
small <- tempfile()
dir.create(small)
writeLines("library(shiny)", file.path(small, "app.R"))
options(repos = c(CRAN = "https://packagemanager.posit.co/cran/latest"))
rsconnect::writeManifest(small, appFiles = "app.R", appPrimaryDoc = "app.R")
manifest <- jsonlite::read_json(file.path(small, "manifest.json"))
stopifnot("shiny" %in% names(manifest$packages), !any(ready_made %in% names(manifest$packages)))
files <- setdiff(list.files(to[1], recursive = TRUE, all.files = TRUE), "manifest.json")
manifest$files <- lapply(as.list(tools::md5sum(stats::setNames(file.path(to[1], files), files))),
                         function(sum) list(checksum = unname(sum)))
names(manifest$files) <- files
jsonlite::write_json(manifest, file.path(to[1], "manifest.json"), auto_unbox = TRUE, null = "null", pretty = TRUE)

version <- have[match(ready_made, rownames(have)), "Version"]
writeLines(c("# Ready-made packages", "",
             "These are copies of the packages on [CRAN](https://cran.r-project.org), where their source code and licenses are, without help files and debugging information. secondopinion comes from this repository.", "",
             sprintf("- %s %s", ready_made, version)), file.path(to[1], "PACKAGES.md"))
cat(manifest$platform, "\nFrom Posit:", names(manifest$packages), "\nReady-made:", paste(ready_made, version), "\n")
