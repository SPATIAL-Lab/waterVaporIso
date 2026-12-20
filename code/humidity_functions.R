#### Humidity-correction helper functions ####
library(readxl)

# ---- parse one hand-typed date cell ----
# Cells come in as text (read with col_types = "text"). They can be:
#   Excel serial number   "44446.554166666669"
#   text date-times       "2025/06/24 22:49:02", "2024/12/18", "6/26/2025  18:00:00 PM", "8/27/2024  13.37 AM"
#   words, not dates      "ongoing", "still at field"
# Returns a Date (time of day dropped), or NA if it is blank / a word / unparseable.
parse_lhd_date <- function(x) {
  x <- trimws(as.character(x))
  if (is.na(x) || x == "") return(as.Date(NA))

  # Excel serial number (days since 1899-12-30)
  if (grepl("^[0-9]+([.][0-9]+)?$", x)) {
    return(as.Date(floor(as.numeric(x)), origin = "1899-12-30"))
  }

  # text: drop the stray AM/PM (times are already 24 h), turn "13.37" into "13:37", squeeze spaces
  y <- gsub("\\s*[AaPp][Mm]\\s*$", "", x)
  y <- gsub("\\s+", " ", y)
  y <- sub("(\\d{1,2})[.](\\d{2})$", "\\1:\\2", y)

  # a 4-digit year first means year/month/day; otherwise it is month/day/year
  # (without this check "12/9/2024" would be read as year 12)
  fmts <- if (grepl("^[0-9]{4}/", y)) c("%Y/%m/%d %H:%M:%S", "%Y/%m/%d %H:%M", "%Y/%m/%d")
          else                        c("%m/%d/%Y %H:%M:%S", "%m/%d/%Y %H:%M", "%m/%d/%Y")
  for (f in fmts) {
    out <- as.POSIXct(y, format = f, tz = "UTC")
    if (!is.na(out)) return(as.Date(out))
  }
  as.Date(NA)   # e.g. "ongoing"
}


# ---- read the LHD info out of ONE workbook ----
# The info sits on the "readme" tab (usually the first sheet): a row of labels with the values in the row
# below. Labels are found by text (not by cell position) because the workbooks were built by hand.
read_lhd_info <- function(file) {
  empty <- data.frame(file = basename(file), path = file, sheet = NA_character_, asset = NA_character_,
                      asset_filename = NA_character_,
                      install = as.Date(NA), uninstall = as.Date(NA),
                      lhd_start = as.Date(NA), lhd_end = as.Date(NA),
                      install_raw = NA_character_, uninstall_raw = NA_character_,
                      lhd_start_raw = NA_character_, lhd_end_raw = NA_character_,
                      notes = NA_character_, problem = NA_character_, stringsAsFactors = FALSE)

  sheets <- tryCatch(excel_sheets(file), error = function(e) NULL)
  if (is.null(sheets)) { empty$problem <- "could not open workbook"; return(empty) }

  # try the readme tab(s) first, then the first sheet, then every other sheet
  order_try <- unique(c(sheets[grepl("readme", sheets, ignore.case = TRUE)], sheets[1], sheets))

  # label text -> which field it is (order matters: "uninstall" contains "install")
  field_of <- function(txt) {
    t <- tolower(txt)
    if (grepl("asset\\s*#|^\\s*l?\\d*\\s*asset", t) && !grepl("date", t)) return("asset")
    if (grepl("un\\s*-?\\s*in?stall|unintall|uninstal", t))                return("uninstall")
    if (grepl("install", t))                                               return("install")
    if (grepl("start", t))                                                 return("lhd_start")
    if (grepl("end", t) && grepl("date", t))                               return("lhd_end")
    if (grepl("^\\s*notes?\\s*$", t))                                      return("notes")
    NA_character_
  }

  for (sh in order_try) {
    d <- tryCatch(read_excel(file, sheet = sh, col_names = FALSE, n_max = 40, col_types = "text",
                             .name_repair = "minimal"), error = function(e) NULL)
    if (is.null(d) || nrow(d) < 2) next
    m <- as.matrix(d)

    # label row = the first row with at least 3 recognised labels
    fields <- apply(m, c(1, 2), function(v) if (is.na(v)) NA_character_ else field_of(v))
    hdr <- which(rowSums(!is.na(fields)) >= 3)[1]
    if (is.na(hdr)) next

    # value for each label: the cell directly below it (skipping blank rows if needed)
    get_below <- function(col) {
      for (r in (hdr + 1):min(hdr + 3, nrow(m))) if (!is.na(m[r, col])) return(m[r, col])
      NA_character_
    }
    val <- list()
    for (col in seq_len(ncol(m))) {
      f <- fields[hdr, col]
      if (!is.na(f) && is.null(val[[f]])) val[[f]] <- get_below(col)
    }

    out <- empty
    out$sheet         <- sh
    out$asset         <- if (!is.null(val$asset)) toupper(trimws(val$asset)) else NA_character_
    out$install_raw   <- if (is.null(val$install))   NA_character_ else val$install
    out$uninstall_raw <- if (is.null(val$uninstall)) NA_character_ else val$uninstall
    out$lhd_start_raw <- if (is.null(val$lhd_start)) NA_character_ else val$lhd_start
    out$lhd_end_raw   <- if (is.null(val$lhd_end))   NA_character_ else val$lhd_end
    out$notes         <- if (is.null(val$notes))     NA_character_ else val$notes
    out$install   <- parse_lhd_date(out$install_raw)
    out$uninstall <- parse_lhd_date(out$uninstall_raw)
    out$lhd_start <- parse_lhd_date(out$lhd_start_raw)
    out$lhd_end   <- parse_lhd_date(out$lhd_end_raw)

    # asset number from the filename (A + 5 digits) as a cross-check / fallback
    fn <- regmatches(basename(file), regexpr("A[0-9]{5}", basename(file)))
    out$asset_filename <- if (length(fn)) fn else NA_character_
    if (is.na(out$asset) || !grepl("^A[0-9]{5}$", out$asset)) {
      out$asset <- out$asset_filename
    }

    # flag anything odd so it can be checked by hand
    prob <- character()
    if (is.na(out$asset))                                          prob <- c(prob, "no asset number")
    if (!is.na(out$asset_filename) && !is.na(out$asset) &&
        out$asset != out$asset_filename)                           prob <- c(prob, "asset differs from filename")
    if (is.na(out$install))                                        prob <- c(prob, "install date missing/unparsed")
    if (is.na(out$lhd_start))                                      prob <- c(prob, "LHD start missing/unparsed")
    if (is.na(out$lhd_end))                                        prob <- c(prob, "LHD end missing/unparsed")
    if (!is.na(out$lhd_start) && !is.na(out$lhd_end) &&
        out$lhd_end < out$lhd_start)                               prob <- c(prob, "LHD end before start")
    out$problem <- if (length(prob)) paste(prob, collapse = "; ") else NA_character_
    return(out)
  }

  empty$problem <- "no sheet with install/uninstall/start/end labels found"
  empty
}


# ---- read every LHD workbook under a folder into one table ----
# One row per workbook. Dates are Date (no time of day); *_raw columns keep the text as typed.
# An uninstall date of "ongoing" / "still at field" becomes NA (see uninstall_raw).
# Rows with a non-NA `problem` need a manual look.
# simple = TRUE returns only unique site, asset, install, uninstall, lhd_start, lhd_end
# (so a deployment with several LHD tests has several rows).
read_lhd_metadata <- function(dir = "data/lhd/lhd_raw", dedupe = TRUE, simple = FALSE) {
  files <- list.files(dir, pattern = "LHD_plots?_.*[.]xlsx$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  files <- files[!grepl("^~[$]", basename(files))]          # Excel lock/temp files
  if (dedupe) {
    # some workbooks are saved twice (loose in lhd_raw/ and inside a site/year subfolder): keep the deepest copy
    depth <- lengths(strsplit(files, "/"))
    files <- files[order(-depth)]
    files <- files[!duplicated(basename(files))]
  }
  res <- do.call(rbind, lapply(files, read_lhd_info))

  # site and file-year from the folder / filename, e.g. D05_UNDE_LHD_plots_2025_Apr_A72238.xlsx
  res$site <- sub("^D[0-9]+_([A-Z]{4})_.*$", "\\1", res$file)
  res$file_year <- as.integer(ifelse(grepl("(19|20)[0-9]{2}", res$file),
                                     sub("^.*?((19|20)[0-9]{2}).*$", "\\1", res$file, perl = TRUE), NA))
  res <- res[order(res$site, res$lhd_start, res$file), ]

  # simple = TRUE: only the unique site x asset x install/uninstall x LHD start/end combinations
  if (simple) {
    res <- unique(res[, c("site", "asset", "install", "uninstall", "lhd_start", "lhd_end")])
    res <- res[!is.na(res$asset), ]                       # drops workbooks with no info tab
    res <- res[order(res$site, res$install, res$lhd_start), ]
    rownames(res) <- NULL
    return(res)
  }

  rownames(res) <- NULL
  res[, c("site", "file_year", "asset", "install", "uninstall", "lhd_start", "lhd_end",
          "install_raw", "uninstall_raw", "lhd_start_raw", "lhd_end_raw", "notes",
          "problem", "asset_filename", "sheet", "file", "path")]
}


# ---- drop obvious outlier injections from one site's LHD data ----
# lhd: a data frame from data/lhd/SITE_lhd.csv (any months/years, columns as read with check.names = TRUE).
# Each humidity step (source_file x Job x Method) keeps its last n_last injections. Those injections should
# agree with each other, so an injection is an outlier if d18O or dD is further than max_dev from the MEDIAN of
# its own step (the median ignores the outlier itself, so one bad injection can't hide). A flagged injection is
# removed from the whole data frame (both isotopes), so it can't skew the curve fit or the "true" standard value.
# The within-step test is used instead of a test against the fitted curve because the curve is steep at low
# humidity, so real low-humidity points look like outliers to a curve-based test.
drop_lhd_outliers <- function(lhd, max_dev = c(d18O = 2, dD = 10), n_last = 3, verbose = FALSE) {
  lhd$.row <- seq_len(nrow(lhd))
  d <- lhd[order(lhd$source_file, lhd$Line), ]
  d <- d[ave(seq_len(nrow(d)), d$source_file, d$Job, d$Method,
             FUN = function(i) seq_along(i) > length(i) - n_last) == 1, ]
  g <- interaction(d$source_file, d$Job, d$Method, drop = TRUE)

  step_dev <- function(x) abs(x - ave(x, g, FUN = function(v) median(v, na.rm = TRUE)))
  bad <- step_dev(d$d.18_16.Mean) > max_dev[["d18O"]] | step_dev(d$d.D_H.Mean) > max_dev[["dD"]]
  bad[is.na(bad)] <- FALSE

  if (verbose && any(bad)) {
    print(d[bad, c("source_file", "Line", "Method", "H2O_Mean", "d.18_16.Mean", "d.D_H.Mean")], row.names = FALSE)
  }
  out <- lhd[!(lhd$.row %in% d$.row[bad]), ]
  out$.row <- NULL
  attr(out, "n_dropped") <- sum(bad)
  out
}


# ---- drop outlier injections by standard deviation, then keep the last n_last good injections per step ----
# Same input as drop_lhd_outliers(), but a different rule. Within each humidity step (source_file x Job x Method)
# an injection is an outlier if its d18O or dD is more than n_sd standard deviations from the MEAN of ALL the
# injections in that step. Outliers are removed, then only the last n_last remaining injections of each step are
# kept (the earlier injections are dropped too, so what is returned is ready to fit a curve to).
# A step with 1 injection, or identical injections, has no standard deviation and nothing is flagged.
# Note: n_sd = 1 flags about a third of normally scattered data per isotope (roughly 40% with both isotopes),
# so 2 or more is a more usual cutoff. The standard deviation also includes the outlier itself, so with very
# few injections in a step a single bad value can hide.
# Returns the kept rows in their original order; attr "n_dropped" = number of outliers flagged.

# drop_lhd_outliers_sd <- function(lhd, n_sd = 1, n_last = 3, verbose = FALSE) {
#   lhd$.row <- seq_len(nrow(lhd))
#   d <- lhd[order(lhd$source_file, lhd$Line), ]
#   g <- interaction(d$source_file, d$Job, d$Method, drop = TRUE)
# 
#   step_z <- function(x) {
#     abs(x - ave(x, g, FUN = function(v) mean(v, na.rm = TRUE))) /
#       ave(x, g, FUN = function(v) sd(v, na.rm = TRUE))
#   }
#   bad <- step_z(d$d.18_16.Mean) > n_sd | step_z(d$d.D_H.Mean) > n_sd
#   bad[is.na(bad)] <- FALSE
# 
#   if (verbose && any(bad)) {
#     print(d[bad, c("source_file", "Line", "Method", "H2O_Mean", "d.18_16.Mean", "d.D_H.Mean")], row.names = FALSE)
#   }
# 
#   d <- d[!bad, ]
#   keep <- ave(seq_len(nrow(d)), d$source_file, d$Job, d$Method,
#               FUN = function(i) seq_along(i) > length(i) - n_last) == 1
#   out <- d[keep, ]
#   out <- out[order(out$.row), ]
#   out$.row <- NULL
#   attr(out, "n_dropped") <- sum(bad)
#   out
# }
