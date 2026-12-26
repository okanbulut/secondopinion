first_number <- function(x) as.numeric(unlist(x))[1]
quiet <- function(expr) {
  utils::capture.output(value <- suppressMessages(suppressWarnings(expr)))
  value
}
kept <- new.env()
B <- function(d) d[1:8]
O <- function(d) d[9:14]
ir <- function(m) as.matrix(mirt::coef(m, IRTpars = TRUE, simplify = TRUE)$items)
calls <- list(
  list("mirt", "Rasch difficulty 1", function(d) ir(kept$r <- mirt::mirt(B(d), 1, "Rasch", verbose = FALSE))[1, 2]),
  list("mirt", "2PL slope 1", function(d) ir(kept$m <- mirt::mirt(B(d), 1, "2PL", verbose = FALSE, SE = TRUE))[1, 1]),
  list("mirt", "2PL SE slope 1", function(d) mirt::coef(kept$m, IRTpars = TRUE, printSE = TRUE)[[1]][2, 1]),
  list("mirt", "2PL EAP person 1", function(d) mirt::fscores(kept$m)[1]),
  list("mirt", "3PL loglik", function(d) mirt::extract.mirt(mirt::mirt(B(d), 1, "3PL", verbose = FALSE, technical = list(NCYCLES = 2000)), "logLik")),
  list("mirt", "GRM slope 1", function(d) ir(mirt::mirt(O(d), 1, "graded", verbose = FALSE))[1, 1]),
  list("mirt", "GPCM slope 1", function(d) ir(mirt::mirt(O(d), 1, "gpcm", verbose = FALSE))[1, 1]),
  list("TAM", "Rasch difficulty 1", function(d) TAM::tam.mml(B(d), verbose = FALSE)$xsi[1, 1]),
  list("TAM", "2PL slope 1", function(d) (kept$t <- TAM::tam.mml.2pl(B(d), irtmodel = "2PL", verbose = FALSE))$item_irt$alpha[1]),
  list("TAM", "2PL EAP person 1", function(d) kept$t$person$EAP[1]),
  list("TAM", "GPCM slope 1", function(d) TAM::tam.mml.2pl(O(d), irtmodel = "GPCM", verbose = FALSE)$item_irt$alpha[1]),
  list("ltm", "Rasch slope", function(d) stats::coef(ltm::rasch(B(d)))[1, 2]),
  list("ltm", "2PL slope 1", function(d) { x <- B(d); coef(kept$l <- ltm::ltm(x ~ z1))[1, 2] }),
  list("ltm", "3PL loglik", function(d) logLik(ltm::tpm(B(d)))),
  list("ltm", "GRM slope 1", function(d) coef(ltm::grm(O(d)))[1, 4]),
  list("ltm", "GPCM slope 1", function(d) coef(ltm::gpcm(O(d)))[1, 4]),
  list("eRm", "Rasch easiness 1", function(d) coef(eRm::RM(B(d)))[1]),
  list("eRm", "PCM easiness 1", function(d) coef(eRm::PCM(O(d)))[1])
)

run_calls <- function(d) {
  loaded <- list()
  rows <- lapply(calls, function(x) {
    pkg <- x[[1]]
    if (is.null(loaded[[pkg]])) {
      loaded[[pkg]] <<- system.time(
        ok <- tryCatch({ loadNamespace(pkg); "" }, error = conditionMessage)
      )[["elapsed"]]
    }
    message <- ""
    secs <- system.time(
      value <- tryCatch(first_number(quiet(x[[3]](d))),
                        error = function(e) { message <<- conditionMessage(e); NA_real_ })
    )[["elapsed"]]
    version <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "none")
    data.frame(package = pkg, version = version, what = x[[2]],
               value = sprintf("%.12f", value), load_s = loaded[[pkg]], run_s = secs,
               message = gsub("[\t\r\n]+", " ", message))
  })
  do.call(rbind, rows)
}
