# OFFLINE ONLY. Run in a private environment with access to original Parquet.
# Do not deploy this file or R/data.R or original Parquet files to the public host.
suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(lubridate)
  library(sf)
})

source('R/data.R')
original <- load_static_data()
SOURCE_TZ <- 'America/Los_Angeles'
DISPLAY_TZ <- 'America/Chicago'
OUT_DIR <- 'public_data'
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

fix_meta_clock <- function(df) {
  stamp <- paste(as.character(df$ds), sprintf('%04d', as.integer(as.character(df$hour))))
  pacific <- as.POSIXct(stamp, format = '%Y-%m-%d %H%M', tz = SOURCE_TZ)
  if (anyNA(pacific)) stop('Invalid Meta time stamp')
  df$datetime <- lubridate::with_tz(pacific, DISPLAY_TZ)
  df$date <- as.Date(df$datetime, tz = DISPLAY_TZ)
  df$time_label <- format(df$datetime, '%I:%M %p', tz = DISPLAY_TZ)
  df
}

# Published values are approximations only; no unbinned count columns are written.
BING_BREAKS <- c(0,10,50,100,200,300,500,1000,2000,3000,5000)
TOTAL_BREAKS <- c(0,10,50,100,200,300,500,1000,2000,4000)
TOTAL_LABELS <- c('0–9','10–49','50–99','100–199','200–299','300–499',
                  '500–999','1,000–1,999','2,000–3,999','4,000+')
# Continuous coloring is applied by the public app to the *published lower bound*.
# This preparation step never exports raw totals or precise tile colors.

fmt <- function(x) format(x, big.mark = ',', scientific = FALSE, trim = TRUE)

band <- function(x, breaks, above_step = 5000, signed = FALSE,
                 open_last = FALSE, suppress_below = FALSE) {
  label <- rep('N/A', length(x))
  midpoint <- rep(NA_real_, length(x))
  published_lower <- rep(NA_real_, length(x))
  valid <- is.finite(x) & (signed | x >= 0)
  if (suppress_below) {
    # No publishable exact counts below 10: show suppression explicitly.
    suppressed <- is.finite(x) & x >= 0 & x < 10
    label[suppressed] <- 'Suppressed (<10)'
    valid <- valid & x >= 10
  }
  if (!any(valid)) return(list(label=label, midpoint=midpoint, lower=published_lower))
  v <- x[valid]
  mag <- abs(v)
  ix <- pmax(1L, findInterval(mag, breaks))
  last <- length(breaks)
  lower <- breaks[pmin(ix,last)]
  upper <- ifelse(ix < last, breaks[pmin(ix+1L,last)] - 1, NA_real_)
  beyond <- ix >= last
  if (any(beyond)) {
    if (open_last) {
      upper[beyond] <- NA_real_
    } else {
      lower[beyond] <- breaks[last] + floor((mag[beyond] - breaks[last])/above_step)*above_step
      upper[beyond] <- lower[beyond]+above_step-1
    }
  }
  mid <- ifelse(is.na(upper), lower, floor((lower + upper)/2))
  midpoint[valid] <- if (signed) sign(v)*mid else mid
  published_lower[valid] <- lower
  positive_label <- ifelse(is.na(upper), paste0(fmt(lower), '+'),
                           paste0(fmt(lower), '–', fmt(upper)))
  if (signed) {
    negative <- ifelse(is.na(upper), paste0('-', fmt(lower), ' or fewer'),
                       paste0('-', fmt(upper), ' to -', fmt(pmax(1, lower))))
    positive <- ifelse(is.na(upper), paste0('+',fmt(lower),'+'),
                       paste0('+', fmt(pmax(1,lower)), ' to +', fmt(upper)))
    # Tiny signed differences share a single range; don't expose 0 or +/-1.
    positive_label <- ifelse(mag < 10, '−9 to +9',
                             ifelse(v < 0, negative, positive))
    midpoint[valid] <- ifelse(mag < 10, 0, midpoint[valid])
  }
  label[valid] <- positive_label
  list(label=label, midpoint=midpoint, lower=published_lower)
}

county <- fix_meta_clock(original$county_df)
# County public count bins: precise published brackets, not raw values.
# 0-9 suppressed; 10-19, 20-49, 50-99, 100-199, 200-499,
# 500-999, 1,000-1,999, 2,000-4,999, 5,000-7,499, 7,500-9,999,
# 10,000-14,999, 15,000-19,999, 20,000-24,999, 25,000-29,999,
# 30,000-39,999, 40,000-49,999, 50,000-74,999, 75,000-99,999,
# 100,000-149,999, 150,000-199,999, 200,000+.
COUNTY_BREAKS <- c(
  0, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000,
  7500, 10000, 15000, 20000, 25000, 30000, 40000,
  50000, 75000, 100000, 150000, 200000
)
county_crisis <- band(county$n_crisis, COUNTY_BREAKS, open_last=TRUE,
                      suppress_below=TRUE)
county_base <- band(county$n_baseline, COUNTY_BREAKS, open_last=TRUE,
                    suppress_below=TRUE)
county_diff <- band(county$n_difference, COUNTY_BREAKS, open_last=TRUE,
                    signed=TRUE)
# Retain 1-decimal disclosed percentage only; never write source precision.
county_public <- data.frame(
  county_geoid=as.character(county$county_geoid),
  county_name=as.character(county$county_name),
  county_state=as.character(county$county_state),
  county_label=as.character(county$county_label),
  datetime=county$datetime, date=county$date, time_label=county$time_label,
  percent_change=round(county$percent_change,1),
  n_crisis=county_crisis$midpoint, n_crisis_band=county_crisis$label,
  n_baseline=county_base$midpoint, n_baseline_band=county_base$label,
  n_difference=county_diff$midpoint, n_difference_band=county_diff$label
)

bing <- fix_meta_clock(original$scatter_df)
bing_crisis <- band(bing$n_crisis, TOTAL_BREAKS, open_last=TRUE)
bing_diff <- band(bing$n_difference, BING_BREAKS, signed=TRUE)
# Each map tile's color will derive ONLY from its published range minimum.
bing_public <- data.frame(
  quadkey=as.character(bing$quadkey),
  datetime=bing$datetime, date=bing$date, time_label=bing$time_label,
  tile_west=bing$tile_west, tile_south=bing$tile_south,
  tile_east=bing$tile_east, tile_north=bing$tile_north,
  percent_change=round(bing$percent_change,1),
  n_crisis=bing_crisis$midpoint, n_crisis_band=bing_crisis$label,
  n_crisis_lower=bing_crisis$lower,
  n_difference=bing_diff$midpoint, n_difference_band=bing_diff$label
)

# Defense-in-depth: explicit export schemas; no raw data frames serialized.
stopifnot(!any(c('reported_difference','reported_percent_change','n_baseline_raw') %in% names(bing_public)))
arrow::write_parquet(county_public, file.path(OUT_DIR,'county_public.parquet'))
arrow::write_parquet(bing_public, file.path(OUT_DIR,'bing_public.parquet'))
sf::st_write(original$counties, file.path(OUT_DIR,'counties_public.geojson'),
             delete_dsn=TRUE, quiet=TRUE)
saveRDS(list(total_labels=TOTAL_LABELS, total_min=10, total_max=4000),
        file.path(OUT_DIR,'legend_public.rds'))
message('Public-only files created in ', OUT_DIR, '. Review before deployment.')
