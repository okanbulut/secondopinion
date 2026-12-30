# Starts the app inside a browser. build.R packs the installed secondopinion
# package next to this file, because it is not in the browser's R library.
library(shiny)
lib <- file.path(tempdir(), "lib")
utils::untar("secondopinion.tar.gz", exdir = lib, tar = "internal")
.libPaths(c(lib, .libPaths()))

# The packages of each analysis that the browser has. OpenMx has no browser version.
options(secondopinion.cfa = c("lavaan", "sem"),
        secondopinion.efa = c("psych", "factanal", "lavaan", "EFAtools"),
        secondopinion.irt = c("mirt", "TAM", "ltm", "eRm"))
# Shows a link to the fast version.
options(secondopinion.where = "browser")
# psych would start extra copies of R, which a browser can't do.
options(mc.cores = 1)

# The statistics packages are not needed to open the page. build.R puts them in
# the folder "packages" of the site, and the app loads them with this function.
# The page already downloads them in the background (see loading.html).
options(secondopinion.load = function(packages, session) {
  at <- session$clientData
  folder <- sub("app_[^/]*/?$", "", isolate(at$url_pathname))
  site <- paste0(isolate(at$url_protocol), "//", isolate(at$url_hostname),
                 if (nzchar(isolate(at$url_port))) paste0(":", isolate(at$url_port)), folder)
  # R in the browser fetches missing packages from this address by itself. Without
  # this line it would go to repo.r-wasm.org.
  options(webr_pkg_repos = paste0(site, "packages"))
  packages <- packages[!vapply(packages, function(p) nzchar(system.file(package = p)), NA)]
  # Found this way because shinylive would otherwise look for webr online.
  if (!length(packages)) return()
  # Its warnings are about how packages are stored, so visitors can't use them.
  suppressWarnings(asNamespace("webr")$install(packages, repos = paste0(site, "packages"), quiet = TRUE))
  missing <- packages[!vapply(packages, function(p) nzchar(system.file(package = p)), NA)]
  if (length(missing)) {
    stop("These packages could not be downloaded: ", paste(missing, collapse = ", "),
         ". Check your connection and try again.", call. = FALSE)
  }
})

# The name is in a variable because shinylive would otherwise see it and ask the
# online R library for a package that isn't there.
packed <- "secondopinion"
source(system.file("app", "app.R", package = packed))$value
