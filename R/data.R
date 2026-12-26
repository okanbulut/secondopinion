#' Read a data file
#'
#' Reads a CSV or SPSS (`.sav`) file. Values that an SPSS file marks as missing
#' are read as missing.
#'
#' @param path Path to the file.
#' @return A data frame.
#' @examples
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' head(d)
#' @export
read_data <- function(path) {
  if (!file.exists(path)) stop("Can't find the file ", path, ".", call. = FALSE)
  type <- tolower(tools::file_ext(path))
  if (!type %in% c("csv", "sav")) {
    stop("The file must be a CSV or SPSS (.sav) file.", call. = FALSE)
  }
  if (file.size(path) == 0) stop("The file is empty.", call. = FALSE)
  if (type == "sav") {
    if (!requireNamespace("haven", quietly = TRUE)) {
      stop("Reading SPSS files needs the haven package. Install it first.", call. = FALSE)
    }
    return(as.data.frame(haven::read_sav(path)))
  }
  header <- readLines(path, n = 1, warn = FALSE)
  if (!length(header) || !nzchar(trimws(header))) stop("The file is empty.", call. = FALSE)
  semicolons <- grepl(";", header, fixed = TRUE) && !grepl(",", header, fixed = TRUE)
  read <- if (semicolons) utils::read.csv2 else utils::read.csv
  read(path, check.names = FALSE, na.strings = c("", "NA"), fileEncoding = "UTF-8-BOM")
}

#' Prepare items for analysis
#'
#' Picks the items, reverses the ones you mark, and keeps only the rows where
#' every item was answered.
#'
#' @param data A data frame.
#' @param items Names or column numbers of the items. At least 3.
#' @param reverse Names or column numbers of the reverse-worded items.
#' @param range The lowest and highest possible answers, such as `c(1, 5)`.
#'   Used for reversing and for counting response options. If you leave it out,
#'   both are based on the answers found in the data.
#' @return A list of class `so_data` with the prepared `items`, row counts,
#'   the number of response options and skewness of each item, and items that
#'   seem to be reversed but were not marked.
#' @examples
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' prepare_data(d, items = 1:6)$n_used
#' @export
prepare_data <- function(data, items, reverse = NULL, range = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  items <- column_names(data, items)
  reverse <- column_names(data, reverse)
  if (length(items) < 3) stop("Choose at least 3 items.", call. = FALSE)
  if (length(extra <- setdiff(reverse, items))) {
    stop("Reversed items must be among the chosen items: ", list_names(extra), ".", call. = FALSE)
  }

  x <- as.data.frame(lapply(stats::setNames(items, items), function(n) as_numbers(data[[n]], n)),
                     check.names = FALSE, optional = TRUE)
  names(x) <- items
  notes <- character()

  warn_missing_codes(x)
  warn_id_columns(x)

  given <- range
  if (!is.null(given)) check_range(x, given)
  if (length(reverse)) {
    if (is.null(given)) {
      range <- range(unlist(x), na.rm = TRUE)
      notes <- paste0("Reversed items were flipped using the range of answers found, ",
                      range[1], " to ", range[2], ".")
    }
    x[reverse] <- lapply(x[reverse], function(v) sum(range) - v)
  }
  all_items <- x

  keep <- stats::complete.cases(x)
  n_total <- nrow(x)
  x <- x[keep, , drop = FALSE]
  rownames(x) <- NULL
  if (nrow(x) < 2) stop("There are not enough complete rows to analyse.", call. = FALSE)
  same <- vapply(x, function(v) length(unique(v)) == 1, NA)
  if (any(same)) {
    stop("Everyone gave the same answer to: ", list_names(items[same]),
         ". Leave out items like this.", call. = FALSE)
  }

  structure(list(
    items = x, n_total = n_total, n_used = nrow(x),
    n_options = count_options(x, given), all_items = all_items,
    skew = vapply(x, skewness, 1),
    negative_items = find_negative_items(x),
    reversed = reverse, notes = notes
  ), class = "so_data")
}

check_range <- function(x, range) {
  if (!is.numeric(range) || length(range) != 2 || anyNA(range) || range[1] >= range[2]) {
    stop("`range` must be the lowest and highest possible answers, such as c(1, 5).", call. = FALSE)
  }
  outside <- vapply(x, function(v) any(v < range[1] | v > range[2], na.rm = TRUE), NA)
  if (any(outside)) {
    stop("These items have answers outside the range you gave: ",
         list_names(names(x)[outside]), ".", call. = FALSE)
  }
}

# Options nobody chose are counted only when the range is given.
count_options <- function(x, range) {
  found <- vapply(x, function(v) length(unique(v)), 1L)
  whole <- all(vapply(x, function(v) all(v == round(v)), NA))
  if (!is.null(range) && whole) found[] <- as.integer(range[2] - range[1] + 1)
  found
}

column_names <- function(data, columns) {
  if (is.null(columns)) return(character())
  if (is.numeric(columns)) {
    bad <- columns[!columns %in% seq_along(data)]
    if (length(bad)) stop("There is no column number ", list_names(bad), ".", call. = FALSE)
    columns <- names(data)[columns]
  }
  bad <- setdiff(columns, names(data))
  if (length(bad)) stop("These columns are not in the data: ", list_names(bad), ".", call. = FALSE)
  if (anyDuplicated(columns)) {
    stop("These columns were chosen more than once: ",
         list_names(unique(columns[duplicated(columns)])), ".", call. = FALSE)
  }
  as.character(columns)
}

list_names <- function(x) paste(x, collapse = ", ")

as_numbers <- function(v, name) {
  if (is.factor(v)) v <- as.character(v)
  number <- if (is.character(v)) suppressWarnings(as.numeric(v)) else as.numeric(v)
  if (any(is.na(number) & !is.na(v) & !(is.character(v) & !nzchar(trimws(v))))) {
    stop("Item ", name, " has text in it. Items must be numbers.", call. = FALSE)
  }
  if (any(is.infinite(number))) stop("Item ", name, " has infinite values.", call. = FALSE)
  number
}

skewness <- function(v) {
  d <- v - mean(v)
  mean(d^3) / mean(d^2)^1.5
}

# A code such as 99 or -9 sits further from the other answers than they are
# spread among themselves.
warn_missing_codes <- function(x) {
  v <- sort(unique(unlist(x)))
  n <- length(v)
  if (n < 3) return(invisible())
  suspect <- c(if (v[n] - v[n - 1] > v[n - 1] - v[1]) v[n],
               if (v[2] - v[1] > v[n] - v[2]) v[1])
  if (length(suspect)) {
    warning("The value ", list_names(suspect), " is far from the other answers. ",
            "If it means missing, change it to missing first.", call. = FALSE)
  }
}

warn_id_columns <- function(x) {
  id <- vapply(x, function(v) {
    v <- v[!is.na(v)]
    length(v) >= 20 && all(v == round(v)) && length(unique(v)) > 0.9 * length(v)
  }, NA)
  if (any(id)) {
    warning("These columns have a different value in nearly every row, so they may be ID numbers: ",
            list_names(names(x)[id]), ".", call. = FALSE)
  }
}

# Items that run against the rest, using the main direction in the correlations.
find_negative_items <- function(x) {
  v <- eigen(stats::cor(x), symmetric = TRUE)$vectors[, 1]
  if (sum(v) < 0) v <- -v
  names(x)[v < -0.1]
}
