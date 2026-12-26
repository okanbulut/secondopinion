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
