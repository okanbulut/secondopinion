# Builds the website into site/public. Run from the top folder of the
# repository, after installing the package.
app <- file.path(tempdir(), "app")
dir.create(app)
file.copy("site/app.R", app)
file.copy("inst/app/www", app, recursive = TRUE)
old <- setwd(dirname(find.package("secondopinion")))
utils::tar(file.path(app, "secondopinion.tar.gz"), "secondopinion", compression = "gzip", tar = "internal")
setwd(old)
shinylive::export(app, "site/public", max_filesize = Inf, template_params = list(
  title = "Second Opinion",
  include_before_body = paste(readLines("site/loading.html"), collapse = "\n")
))
stopifnot(any(grepl('id="loading"', readLines("site/public/index.html"), fixed = TRUE)))

# A small package library for the browser, in the layout R expects.
# This R version must be the one shinylive uses. The website test fails if not.
place <- "bin/emscripten/contrib/4.6"
from <- file.path("https://repo.r-wasm.org", place)
to <- file.path("site/public/packages", place)
dir.create(to, recursive = TRUE)
known <- available.packages(contriburl = from, filters = list())
known <- known[!duplicated(known[, "Package"]), ]
rownames(known) <- known[, "Package"]
needed <- c("psych", "GPArotation", "ltm", "lavaan", "semTools", "MBESS", "rsem", "coefficientalpha",
            "sem", "EFAtools", "mirt", "TAM", "eRm", "haven", "readr") # the browser build of haven still needs readr
stopifnot(needed %in% known[, "Package"])
# mirt loads SimDesign for one helper of a function we don't use. SimDesign needs
# about 50 more packages, and one of them (qs2) has no browser version. A small
# stand-in with that one name takes its place.
stand_in <- file.path(tempdir(), "SimDesign")
dir.create(file.path(stand_in, "R"), recursive = TRUE)
write.dcf(list(Package = "SimDesign", Version = "0.0.0.1", Title = "Stand-in for the Browser",
               Description = "Lets mirt load on the Second Opinion website. It is not the real SimDesign.",
               License = "GPL-3", Author = "Second Opinion", Maintainer = "Second Opinion <none@example.com>"),
          file.path(stand_in, "DESCRIPTION"))
writeLines("export(manageWarnings)", file.path(stand_in, "NAMESPACE"))
writeLines('manageWarnings <- function(...) stop("This part of mirt is not available in the browser.")',
           file.path(stand_in, "R", "stand-in.R"))
known["SimDesign", c("Version", "Depends", "Imports", "LinkingTo")] <- c("0.0.0.1", NA, NA, NA)
all <- unique(c(needed, unlist(tools::package_dependencies(needed, known, recursive = TRUE))))
all <- intersect(all, known[, "Package"])
files <- paste0(all, "_", known[all, "Version"], ".tgz")
for (f in setdiff(files, "SimDesign_0.0.0.1.tgz")) {
  utils::download.file(file.path(from, f), file.path(to, f), mode = "wb", quiet = TRUE)
}
lib <- file.path(tempdir(), "stand-in-library")
dir.create(lib)
utils::install.packages(stand_in, lib, repos = NULL, type = "source", quiet = TRUE)
pack <- file.path(normalizePath(to), "SimDesign_0.0.0.1.tgz")
old <- setwd(lib)
utils::tar(pack, "SimDesign", compression = "gzip", tar = "internal")
setwd(old)
fields <- c("Package", "Version", "Depends", "Imports", "LinkingTo")
write.dcf(known[all, fields], file.path(to, "PACKAGES"))
saveRDS(known[all, fields], file.path(to, "PACKAGES.rds"))
# Largest first, so that the slowest downloads start first.
files <- files[order(-file.size(file.path(to, files)))]
# These, and what only they need, wait until someone asks for them.
when_asked <- c("EFAtools", "mirt", "TAM", "eRm")
early <- tools::package_dependencies(setdiff(needed, when_asked), known, recursive = TRUE)
early <- c(setdiff(needed, when_asked), unlist(early))
late <- !sub("_.*", "", files) %in% early
cat("Later:", files[late], round(sum(file.size(file.path(to, files[late]))) / 1e6, 1), "MB\n")
files <- files[!late]
writeLines(paste0("[", paste0('"', file.path("packages", place, files), '"', collapse = ",\n"), "]"),
           "site/public/packages/list.json")
cat(length(files), "packages,", round(sum(file.size(file.path(to, files))) / 1e6), "MB\n")
