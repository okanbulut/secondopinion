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
# The page asks for R early, but R's own request comes before that one is done,
# so R would be downloaded twice.
page <- readLines("site/public/index.html")
cat(page, sep = "\n")
writeLines(gsub("<link[^>]*R\\.wasm[^>]*>", "", page), "site/public/index.html")
stopifnot(any(grepl('id="loading"', readLines("site/public/index.html"), fixed = TRUE)))

# A small package library for the browser, in the layout R expects.
# This R version must be the one shinylive uses. The website test fails if not.
place <- "bin/emscripten/contrib/4.6"
from <- file.path("https://repo.r-wasm.org", place)
to <- file.path("site/public/packages", place)
dir.create(to, recursive = TRUE)
known <- available.packages(contriburl = from, filters = list())
known <- known[!duplicated(known[, "Package"]), ]
needed <- c("psych", "GPArotation", "ltm", "lavaan", "semTools", "MBESS", "rsem", "coefficientalpha",
            "haven", "readr") # the browser build of haven still needs readr
stopifnot(needed %in% known[, "Package"])
all <- unique(c(needed, unlist(tools::package_dependencies(needed, known, recursive = TRUE))))
all <- intersect(all, known[, "Package"])
files <- paste0(all, "_", known[all, "Version"], ".tgz")
for (f in files) utils::download.file(file.path(from, f), file.path(to, f), mode = "wb", quiet = TRUE)
fields <- c("Package", "Version", "Depends", "Imports", "LinkingTo")
write.dcf(known[all, fields], file.path(to, "PACKAGES"))
# Largest first, so that the slowest downloads start first.
files <- files[order(-file.size(file.path(to, files)))]
writeLines(paste0("[", paste0('"', file.path("packages", place, files), '"', collapse = ",\n"), "]"),
           "site/public/packages/list.json")
cat(length(files), "packages,", round(sum(file.size(file.path(to, files))) / 1e6), "MB\n")
