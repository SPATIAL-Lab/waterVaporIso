## Humidity correction - apply to uncorrected ambient data
#
# Use use Weng et al 2020 decay-like curve on raw data from lhd combined csvs. 
# Can't fit coefficients for different water standards (like Weng), but can fit 
# the raw data to the decay curve they use and correct from there.
#
# https://amt.copernicus.org/articles/13/3167/2020/amt-13-3167-2020.pdf
#
# Steps
#   1) define lhd windows and curves based on metadata file (there is mostly
#      only one lhd test per window, but some windows will contain 2
#      very similar tests, so both are used to fit the curve in step 3). Bad
#      lhd tests have already been (mostly) weeded out
#   2) use only last 3 injections per humidity level and drop outliers (based
#      on absolute distance from the median of the 3 remaining injections)
#   3) fit Weng curve (y = (a / x) + (b * x) + c) and save coefficients per lhd
#      window (one set of coefficients per lhd test window)
#   4) get ambient data, use fit coefficients in the same window, and correct the
#      data
#   5) Add a flag to the data if no curve was associated with that time period
#      or if the data is below 1000 ppm (in which case the correction is highly
#      skewed and suspect)
#
# This is the basic code that could be added to Rich's cal script. 
# Ambient data file is just for testing and should use Rich's H5 file format.
# Produces 4 plots per site per isotope for corrected comparisons
#
# Ambient data: 
# Saved plots: 
#



library(ggplot2)
library(dplyr)
library(lubridate)
library(tidyr)

source("code/humidity_functions.R")


site <- "WOOD"
save_plots <- F   # FALSE = show the plots without saving them




################################################################################
{
# load LHD tests and metadata
lh_curve <- read.csv(paste0("data/lhd/", site, "_lhd.csv")) %>%
  mutate(date = as.Date(parse_date_time(Time.Code, orders = c("Ymd HMS", "mdY HM"))))

lhd_info <- read.csv("data/lhd/lhd_metadata_allsites.csv")


# get LHD curve applicable window dates from metadata
window <- lhd_info %>%
  filter(site == .env$site) %>%
  mutate(lhdWindow_start = as.Date(lhdWindow_start,   format = "%m/%d/%Y"),
         lhdWindow_end   = as.Date(lhdWindow_end, format = "%m/%d/%Y"),   
         lhdWindow_end   = coalesce(lhdWindow_end, Sys.Date()))


# match LHD windows to tests. There should *mostly* be one test per window, but 
# some windows may not have a test. 
# For the windows with 2 tests, I've already determined that both can be used
window <- arrange(window, lhdWindow_start)
lh_curve$window_start <- as.Date(NA)
lh_curve$window_end   <- as.Date(NA)
lh_curve$serial       <- NA_character_

for (i in seq_len(nrow(window))) {
  rows <- which(lh_curve$date >= window$lhdWindow_start[i] & lh_curve$date <= window$lhdWindow_end[i])
  lh_curve$window_start[rows] <- window$lhdWindow_start[i]
  lh_curve$window_end[rows]   <- window$lhdWindow_end[i]
  lh_curve$serial[rows]       <- window$serial[i]
}


# pull out 'true value' of 18O and 2H before filtering to last 3 injections
true <- lh_curve %>%
  filter(Ignore == 0, Good == 1, Method == "20000ppm") %>%
  group_by(window_start) %>%
  summarise(test_start = min(date),
            true_d18O  = mean(d.18_16.Mean, na.rm = TRUE),
            true_dD    = mean(d.D_H.Mean, na.rm = TRUE),
            n          = n())


# only use last 3 injections per humidity (to reduce memory effects)
lh_curve <- lh_curve[order(lh_curve$source_file, lh_curve$Line), ]
lh_curve$injection_good <- ave(seq_len(nrow(lh_curve)),
                               lh_curve$source_file, lh_curve$Job, lh_curve$Method,
                               FUN = function(i) seq_along(i) > length(i) - 3) == 1
lh_curve <- subset(lh_curve, injection_good) # filter on column = true

# drop any outliers (drop values outside max_dev from the median of the 3 injections)
lh_curve <- drop_lhd_outliers(lh_curve, max_dev = c(d18O = 2, dD = 10), n_last = 3, verbose = F)


################################################################################

# get ambient data
# THIS IS JUST FOR TESTING. ADD TO RICH'S CODE TO GET AMBIENT FROM THERE

ambient <- read.csv(paste0("data/iso/iso_", site, "_release2026.csv"))

# drop the validation gas levels (h2oHigh, h2oLow, h2oMed), keep only ambient inlet heights
ambient <- ambient[!ambient$verticalPosition %in% c("h2oHigh", "h2oLow", "h2oMed"), ]

ambient$date <- as.Date(substr(ambient$timeBgn, 1, 10))
ambient$ppmv <- ambient$rtioMoleWetH2o * 1000   # mmol/mol -> ppmv, same units as the LHD curves
min_ppm <- 1000   # data below this humidity is corrected but flagged
all_coefs <- list()   # coefficients for both isotopes
}

################################################################################

# everything below runs once per isotope
for (isotope in c("dD", "d18O")) {

  iso_col  <- c(d18O = "d.18_16.Mean",  dD = "d.D_H.Mean")[[isotope]]    # LHD test notation
  iso_lab  <- c(d18O = "d18O (permil)", dD = "dD (permil)")[[isotope]]
  amb_col  <- c(d18O = "dlta18OH2o",    dD = "dlta2HH2o")[[isotope]]     # ambient data notation
  true_col <- c(d18O = "true_d18O",     dD = "true_dD")[[isotope]]
  lims     <- list(dD = c(-400, 0),     d18O = c(-60, 0))[[isotope]]   # zoomed 1:1 plot

  ################################################################################

  # one Weng curve per LHD test window (y = a / H2O + b * H2O + c):

  # offset from the "true" value of that window, taken from the true table
  lh_iso <- lh_curve   # copy, so one isotope's filtering doesn't affect the other
  lh_iso$offset <- lh_iso[[iso_col]] - true[[true_col]][match(lh_iso$window_start, true$window_start)]

  lh_iso <- lh_iso %>%
    filter(!is.na(window_start), is.finite(offset), is.finite(H2O_Mean))

  coefs <- lh_iso %>%
    group_by(serial, window_start, window_end) %>%
    group_modify(function(d, key) {
      cf <- coef(lm(offset ~ I(1 / H2O_Mean) + H2O_Mean, data = d)) # Weng curve
      data.frame(a = cf[[2]], b = cf[[3]], c = cf[[1]], hmin = min(d$H2O_Mean), hmax = max(d$H2O_Mean))
    }) %>%
    ungroup()
  all_coefs[[isotope]] <- coefs


  ################################################################################

  # give each ambient point the coefs of the window its date falls in
  # - on a shared start/end day the newer window wins
  # - NA = no window with an LHD test
  coefs <- arrange(coefs, window_start)

  win <- rep(NA_integer_, nrow(ambient))
  for (i in seq_len(nrow(coefs))) {
    win[which(ambient$date >= coefs$window_start[i] & ambient$date <= coefs$window_end[i])] <- i
  }

  ambient <- ambient %>%
    select(-any_of(names(coefs))) %>% 
    bind_cols(coefs[win, ])


  ################################################################################

  # add corrected column to the ambient data
  # also add a lhd_flag column for any data that doesn't have a LHD test or is below 
  # 1000 ppm (gets too offset to reliably correct)
  # correct all data (not just below 5000)


  # corrected = measured - curve offset at that humidity
  cor_col <- paste0(isotope, "_cor")   # "dD_cor" or "d18O_cor"

  curve_offset <- ambient$a / ambient$ppmv + ambient$b * ambient$ppmv + ambient$c
  curve_offset[which(ambient$ppmv <= 0)] <- NA   # the curve has no meaning at or below 0 ppmv

  ambient[[cor_col]]      <- ambient[[amb_col]] - curve_offset   # NA where there is no LHD test
  ambient$lhd_flag_min    <- ambient$ppmv < min_ppm              # TRUE = below min_ppm
  ambient$lhd_flag_notest <- is.na(ambient$a)                    # TRUE = no LHD test for this date


  ################################################################################

  # save something similar to the 'cal regressions' in the cal code for the 
  # LHD window coefficients per isotope species


  ################################################################################

  # plot LHD data (offsetted) for each window (one panel per window)
  plot_data <- lh_iso %>%
    filter(!is.na(window_start), is.finite(H2O_Mean), is.finite(offset)) %>%
    mutate(panel = paste(window_start, "to", window_end))

  # Weng curve of each window from its coefficients, over the humidity range of its test
  curve_data <- bind_rows(lapply(seq_len(nrow(coefs)), function(k) {
    cf <- coefs[k, ]
    h  <- seq(cf$hmin, cf$hmax, length.out = 500)
    data.frame(panel = paste(cf$window_start, "to", cf$window_end),
               H2O_Mean = h, offset = cf$a / h + cf$b * h + cf$c)
  }))

  p <- ggplot(plot_data, aes(x = H2O_Mean, y = offset, color = serial)) +
    geom_point() +
    geom_text(data = count(plot_data, panel), aes(x = Inf, y = Inf, label = paste("n =", n)),
              inherit.aes = FALSE, hjust = 1.1, vjust = 1.5) +   # top right corner
    geom_line(data = curve_data, aes(x = H2O_Mean, y = offset), inherit.aes = FALSE) +
    facet_wrap(~ panel) +
    labs(title = paste(site, "- LHD data by test window"),
         x = "H2O (ppmv)", y = paste(iso_lab, "- offset from true"), color = "Analyzer")

  print(p)
  if (save_plots) ggsave(paste0("plots/lhd/corrections/fulltest2/", site, "_by_window_", isotope, ".png"), p,
         width = 12, height = 8, dpi = 200)



  ################################################################################

  # plot raw vs corrected values
  # color <5000 ppm in yellow and <1000 ppm in red
  raw_cor <- ambient %>%
    filter(is.finite(.data[[amb_col]]), is.finite(.data[[cor_col]])) %>%
    mutate(humidity = cut(ppmv, c(0, 1000, 5000, Inf), right = FALSE,
                          labels = c("below 1000", "1000 to 5000", "5000 and up"))) %>%
    arrange(desc(humidity))   # draws the red points last, so they sit on top

  # percent of the plotted points in each humidity range, shown in the legend
  pct <- 100 * prop.table(table(raw_cor$humidity))
  pct_lab <- setNames(sprintf("%s (%.1f%%)", names(pct), pct), names(pct))

  p <- ggplot(raw_cor, aes(x = .data[[amb_col]], y = .data[[cor_col]], color = humidity)) +
    geom_point(size = 0.3) +
    geom_abline(slope = 1, intercept = 0) +   # 1:1 line (no correction)
    scale_color_manual(values = c("below 1000" = "red", "1000 to 5000" = "gold", "5000 and up" = "gray50"),
                       labels = function(x) pct_lab[x]) +
    labs(title = paste(site, "- raw vs LHD corrected"),
         x = paste("raw", iso_lab), y = paste("corrected", iso_lab), color = "H2O (ppmv)") +
    guides(color = guide_legend(override.aes = list(size = 4)))

  print(p)
  if (save_plots) ggsave(paste0("plots/lhd/corrections/fulltest2/", site, "_1to1_", isotope, ".png"), p, width = 9, height = 7, dpi = 200)

  p <- ggplot(raw_cor, aes(x = .data[[amb_col]], y = .data[[cor_col]], color = humidity)) +
    geom_point(size = 0.3) +
    geom_abline(slope = 1, intercept = 0) +   # 1:1 line (no correction)
    scale_color_manual(values = c("below 1000" = "red", "1000 to 5000" = "gold", "5000 and up" = "gray50"),
                       labels = function(x) pct_lab[x]) +
    labs(title = paste(site, "- raw vs LHD corrected"),
         x = paste("raw", iso_lab), y = paste("corrected", iso_lab), color = "H2O (ppmv)") +
    guides(color = guide_legend(override.aes = list(size = 4))) +
    coord_cartesian(ylim = lims, xlim = lims)

  print(p)
  if (save_plots) ggsave(paste0("plots/lhd/corrections/fulltest2/", site, "_1to1_zoomed_", isotope, ".png"), p, width = 9, height = 7, dpi = 200)
  
  
  ################################################################################
  
  # plot time series
  # corrected (blue) on top of raw (gray) through time; below min_ppm not shown
  # keeps every point with a raw value (corrected is NA where there is no LHD test, so only raw shows)
  ts_data <- ambient %>%
    filter(is.finite(.data[[amb_col]])) %>%
    mutate(time = parse_date_time(timeBgn, orders = c("Ymd HMS", "Ymd")))   # midnight has no time part

  p <- ggplot(filter(ts_data, ppmv >= min_ppm), aes(x = time)) +
    geom_point(aes(y = .data[[amb_col]], color = "raw"), size = 0.3) +
    geom_point(aes(y = .data[[cor_col]], color = "corrected"), size = 0.3) +
    scale_color_manual(values = c(raw = "gray60", corrected = "blue"), breaks = c("raw", "corrected")) +
    labs(title = paste(site, "- LHD correction over time, below", min_ppm, "ppm removed"), x = "date", y = iso_lab, color = NULL) +
    guides(color = guide_legend(override.aes = list(size = 4)))

  print(p)
  if (save_plots) ggsave(paste0("plots/lhd/corrections/fulltest2/", site, "_over_time_", isotope, ".png"), p, width = 11, height = 6, dpi = 200)
}


