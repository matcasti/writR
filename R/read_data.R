#' Read a data file, ready for analysis
#'
#' Reads the data of a study from a CSV or text file, an Excel workbook or an
#' SPSS, Stata or SAS file, and fixes on the way the problems that most often
#' stop a first analysis: numbers written with a decimal comma (`130,5`),
#' numbers stored as text, cells such as `"-"` or `"N/A"` that mean a missing
#' value, and column names with spaces or accents that are awkward to type.
#' It then says, in plain words, what it changed and what deserves a look,
#' such as a code like 999 that may stand for a missing value.
#'
#' @param file Path to the file: `.csv`, `.txt` or `.tsv` (any separator,
#'   decimal point or comma, UTF-8 or Latin-1 as Excel saves them), `.xlsx`
#'   or `.xls` (needs the readxl package), `.sav`, `.dta` or `.sas7bdat`
#'   (needs the haven package).
#' @param sheet For Excel files, the sheet to read, by name or number
#'   (default the first).
#' @param na Values that mean "missing". Text such as `"-"` applies to every
#'   column; numbers such as `999` apply to the numeric columns. The default
#'   covers empty cells and the usual marks (`"NA"`, `"N/A"`, `"-"`, `"."`).
#' @param clean_names `TRUE` (default) makes the column names easy to type:
#'   `Reaction time (ms)` becomes `Reaction_time_ms`, and
#'   letters lose their accents. The
#'   original names are kept as labels, so that results, tables and figures
#'   can still use them (see [var_labels()]).
#' @param quiet `TRUE` hides the summary of what was read and changed.
#'
#' @returns A data frame. Columns whose name was changed keep their
#'   original name in their `"label"` attribute; for SPSS, Stata and SAS
#'   files, columns with value labels become factors.
#'
#' @seealso [var_labels()] to use the labels in the text, [desc_table()] to
#'   look at the data, and the article "From a spreadsheet to your thesis"
#'   on the package website.
#'
#' @examples
#' f <- system.file("extdata", "study.csv", package = "writR")
#' d <- read_data(f)
#' head(d)
#'
#' # The original names as labels in sentences and tables
#' old <- options(writR.labels = var_labels(d))
#' results_text(two_sample(d, Group, Systolic_pressure_mmHg))
#' options(old)
#' @export
read_data <- function(file, sheet = 1, na = c("", "NA", "N/A", "n/a", "-", "."),
                      clean_names = TRUE, quiet = FALSE) {
  if (!missing(file)) {
    expr <- substitute(file)
    file <- tryCatch(file, error = function(e)
      stop(sprintf("Write the name of the file in quotes: read_data(\"%s\").", deparse1(expr)),
           call. = FALSE))
  }
  if (missing(file) || !is.character(file) || length(file) != 1L || is.na(file))
    stop("`file` must be the path to a file, in quotes, such as \"data/study.xlsx\".",
         call. = FALSE)
  .check_flag(clean_names, "clean_names")
  .check_flag(quiet, "quiet")
  if (!file.exists(file))
    stop(sprintf(paste("There is no file \"%s\" in the folder R is working in (%s).",
                       "Check the name and its extension, or give the full path."),
                 file, normalizePath(getwd(), winslash = "/", mustWork = FALSE)), call. = FALSE)
  ext <- tolower(tools::file_ext(file))
  # Text marks apply to every column, numeric codes to the numeric columns.
  na_num <- suppressWarnings(as.numeric(na))
  na_txt <- as.character(na)[is.na(na_num)]
  na_num <- na_num[!is.na(na_num)]
  notes <- character()

  d <- switch(ext,
    csv = , txt = , tsv = .read_text(file),
    xlsx = , xls = , xlsm = {
      .need_pkg("readxl", "read Excel files")
      as.data.frame(readxl::read_excel(file, sheet = sheet, na = "", .name_repair = "minimal"),
                    stringsAsFactors = FALSE)
    },
    sav = , dta = , sas7bdat = {
      .need_pkg("haven", "read SPSS, Stata and SAS files")
      raw <- switch(ext, sav = haven::read_sav(file), dta = haven::read_dta(file),
                    sas7bdat = haven::read_sas(file))
      .from_haven(raw)
    },
    stop(sprintf(paste("writR cannot read \".%s\" files. Save the data as .csv or .xlsx,",
                       "or read them with another package and give the data frame to writR."),
                 ext), call. = FALSE))
  if (!ncol(d) || !nrow(d)) stop(sprintf("\"%s\" has no data.", basename(file)), call. = FALSE)

  nm <- names(d)
  nm[is.na(nm) | !nzchar(trimws(nm))] <- paste0("column_", which(is.na(nm) | !nzchar(trimws(nm))))
  names(d) <- nm

  # Text columns: missing marks, then numbers stored as text.
  comma <- character()
  missing_marks <- integer()
  for (j in seq_along(d)) {
    v <- d[[j]]
    if (!is.character(v)) next
    lab <- attr(v, "label", exact = TRUE)
    v <- trimws(v)
    hit <- !is.na(v) & v %in% na_txt
    if (any(hit & v != "")) missing_marks[nm[j]] <- sum(hit & v != "")
    v[hit] <- NA_character_
    num <- .as_number(v)
    if (!is.null(num)) {
      if (isTRUE(attr(num, "comma"))) comma <- c(comma, nm[j])
      attr(num, "comma") <- NULL
      v <- num
    }
    if (!is.null(lab)) attr(v, "label") <- lab
    d[[j]] <- v
  }
  # Numeric codes for missing values.
  coded <- integer()
  if (length(na_num)) for (j in seq_along(d)) {
    v <- d[[j]]
    if (!is.numeric(v)) next
    hit <- !is.na(v) & v %in% na_num
    if (any(hit)) {
      coded[nm[j]] <- sum(hit)
      v[hit] <- NA
      d[[j]] <- v
    }
  }

  renamed <- character()
  if (clean_names) {
    new <- .clean_names(nm)
    ch <- new != nm
    for (j in which(ch)) if (is.null(attr(d[[j]], "label", exact = TRUE)))
      attr(d[[j]], "label") <- nm[j]
    renamed <- stats::setNames(new[ch], nm[ch])
    names(d) <- new
  }

  if (!quiet) {
    out <- sprintf("Read %s rows and %d columns from %s%s.", format(nrow(d), big.mark = ","),
                   ncol(d), basename(file),
                   if (ext %in% c("xlsx", "xls", "xlsm")) sprintf(" (sheet %s)", sheet) else "")
    if (length(renamed))
      out <- c(out, sprintf("Renamed %d column%s so that %s easy to type (the original names are kept as labels): %s.",
                            length(renamed), if (length(renamed) > 1L) "s" else "",
                            if (length(renamed) > 1L) "they are" else "it is",
                            .short_list(sprintf("%s -> %s", names(renamed), renamed))))
    fin <- function(v) if (clean_names && v %in% names(renamed)) renamed[[v]] else v
    if (length(comma))
      out <- c(out, sprintf("Read numbers written with a decimal comma in %s.",
                            .short_list(vapply(comma, fin, ""))))
    if (length(missing_marks))
      out <- c(out, sprintf("Treated as missing: %s.",
                            .short_list(sprintf("%s (%d cell%s)", vapply(names(missing_marks), fin, ""),
                                                missing_marks, ifelse(missing_marks > 1L, "s", "")))))
    if (length(coded))
      out <- c(out, sprintf("Treated the codes %s as missing in %s.", paste(format(na_num), collapse = ", "),
                            .short_list(sprintf("%s (%d)", vapply(names(coded), fin, ""), coded))))
    out <- c(out, .data_warnings(d, na_num))
    message(paste(out, collapse = "\n"))
  }
  d
}

#' Read a delimited text file as text, in UTF-8 or, failing that, Latin-1.
#' @noRd
.read_text <- function(file) {
  # The separator is the one found the same number of times in each of the
  # first lines (the most often, if several), so that names with spaces or
  # commas do not mislead the automatic detection.
  head <- readLines(file, n = 6L, warn = FALSE)
  head <- head[grepl("[^[:space:]]", head, useBytes = TRUE)]
  cand <- c(";", "\t", ",", "|")
  cnt <- vapply(cand, function(ch) {
    k <- lengths(regmatches(head, gregexpr(ch, head, fixed = TRUE, useBytes = TRUE)))
    if (length(k) && all(k == k[1L])) k[1L] else 0L
  }, 0L)
  sep <- if (max(cnt) > 0L) cand[which.max(cnt)] else "auto"
  rd <- function(enc) data.table::fread(file, sep = sep, colClasses = "character", na.strings = NULL,
                                        encoding = enc, data.table = FALSE, check.names = FALSE,
                                        showProgress = FALSE, strip.white = TRUE, fill = TRUE)
  d <- rd("UTF-8")
  bad <- function(d) !all(validUTF8(c(names(d), unlist(d, use.names = FALSE)[!is.na(unlist(d))])))
  if (bad(d)) {
    d <- rd("Latin-1")
    names(d) <- enc2utf8(names(d))
    d[] <- lapply(d, enc2utf8)
  }
  d
}

#' A text vector as numbers, when every value is a number (decimal point or
#' decimal comma); NULL otherwise. Marks the comma case.
#' @noRd
.as_number <- function(v) {
  x <- v[!is.na(v)]
  if (!length(x)) return(NULL)
  num <- "^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$"
  if (all(grepl(num, x))) return(as.numeric(v))
  cm <- "^[-+]?[0-9]+(,[0-9]+)?$"
  if (all(grepl(cm, x)) && any(grepl(",", x, fixed = TRUE))) {
    out <- as.numeric(sub(",", ".", v, fixed = TRUE))
    attr(out, "comma") <- TRUE
    return(out)
  }
  NULL
}

#' Names that can be typed without quotes or backticks.
#' @noRd
.clean_names <- function(nm) {
  # Letters with accents, written as escapes so that the code stays ASCII.
  from <- paste0("\u00e1\u00e9\u00ed\u00f3\u00fa\u00e0\u00e8\u00ec\u00f2\u00f9",
                 "\u00e4\u00eb\u00ef\u00f6\u00fc\u00e2\u00ea\u00ee\u00f4\u00fb",
                 "\u00e3\u00f5\u00e7\u00f1",
                 "\u00c1\u00c9\u00cd\u00d3\u00da\u00c0\u00c8\u00cc\u00d2\u00d9",
                 "\u00c4\u00cb\u00cf\u00d6\u00dc\u00c2\u00ca\u00ce\u00d4\u00db",
                 "\u00c3\u00d5\u00c7\u00d1")
  to <- "aeiouaeiouaeiouaeiouaocnAEIOUAEIOUAEIOUAEIOUAOCN"
  x <- chartr(from, to, enc2utf8(nm))
  x <- gsub("%", "pct", x, fixed = TRUE)
  x <- gsub("[^A-Za-z0-9_]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x <- gsub("_+", "_", x)
  x[!nzchar(x)] <- "column"
  x <- ifelse(grepl("^[0-9]", x), paste0("x", x), x)
  make.unique(x, sep = "_")
}

#' Factors from the value labels of SPSS, Stata and SAS columns, keeping the
#' variable labels.
#' @noRd
.from_haven <- function(raw) {
  d <- as.data.frame(raw, stringsAsFactors = FALSE)
  for (j in seq_along(d)) {
    v <- d[[j]]
    lab <- attr(v, "label", exact = TRUE)
    # Value labels become levels only when every value has one, so that a
    # numeric column with a label on a code such as 99 stays numeric.
    if (inherits(v, "haven_labelled")) {
      vals <- unclass(v)
      if (all(vals[!is.na(vals)] %in% attr(v, "labels"))) v <- haven::as_factor(v, levels = "labels")
    }
    v <- haven::zap_formats(haven::zap_widths(v))
    if (inherits(v, "haven_labelled")) v <- as.vector(haven::zap_labels(v))
    if (!is.null(lab)) attr(v, "label") <- lab
    d[[j]] <- v
  }
  d
}

#' Stop with a message on how to install a suggested package.
#' @noRd
.need_pkg <- function(pkg, what) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop(sprintf("To %s, install the %s package once with install.packages(\"%s\").",
                 what, pkg, pkg), call. = FALSE)
}

#' A list of at most six items, with the count of the rest.
#' @noRd
.short_list <- function(x) {
  if (length(x) <= 6L) return(paste(x, collapse = ", "))
  sprintf("%s and %d more", paste(x[1:6], collapse = ", "), length(x) - 6L)
}

#' Things worth a look before the analysis: codes that may mean missing,
#' text columns that are almost numbers, and groups coded as numbers.
#' @noRd
.data_warnings <- function(d, na_num) {
  out <- character()
  codes <- c(-9999, -999, -99, -9, 99, 999, 9999, 99999)
  for (nm in names(d)) {
    v <- d[[nm]]
    if (is.numeric(v)) {
      ok <- v[!is.na(v)]
      if (length(ok) < 5L) next
      for (k in setdiff(codes, na_num)) {
        rest <- ok[ok != k]
        if (!any(ok == k) || length(rest) < 4L) next
        q <- stats::quantile(rest, c(0.25, 0.75), names = FALSE)
        if (k > q[2L] + 3 * max(diff(q), stats::sd(rest), 1e-8) ||
            k < q[1L] - 3 * max(diff(q), stats::sd(rest), 1e-8))
          out <- c(out, sprintf(paste("Check: %s has the value %s in %d row%s, far from the rest.",
                                      "If it means a missing value, read the file again with",
                                      "na = c(\"\", \"NA\", \"-\", %s)."),
                                nm, format(k), sum(ok == k), if (sum(ok == k) > 1L) "s" else "",
                                format(k)))
      }
    } else if (is.character(v)) {
      x <- v[!is.na(v)]
      if (length(x) < 5L) next
      isnum <- grepl("^[-+]?[0-9]+([.,][0-9]+)?$", x)
      if (mean(isnum) >= 0.8 && !all(isnum))
        out <- c(out, sprintf(paste("Check: %s is mostly numbers but is read as text because of",
                                    "%s. Correct those cells, or add them to `na`."),
                              nm, .short_list(sprintf("\"%s\"", unique(x[!isnum])))))
    }
  }
  out
}
