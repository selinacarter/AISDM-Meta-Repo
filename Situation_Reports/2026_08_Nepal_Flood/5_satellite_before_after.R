# ==============================================================================
# 6_satellite_before_after.R
# Before/after satellite panels of the flood path (Langtang -> Trishuli valley),
# in the style of ESA's "Nepal glacier collapse and flood - before and after".
#
# Imagery: NASA GIBS (free, no key), Harmonized Landsat-Sentinel (HLS) true colour,
# fetched by date via WMS and cached in ./map_cache. Needs internet on YOUR machine.
#
# WHY THE SEARCH: HLS only has imagery on days a satellite actually passed over this
# tile (Sentinel-2 every ~5 days, Landsat every ~8-16), and monsoon cloud is heavy.
# A date with no pass comes back as a BLACK image. So instead of fixed dates, we scan
# a date window and keep the first image that (a) has real data and (b) is clear enough,
# trying both Sentinel-2 (S30) and Landsat (L30). The panel title shows the date and
# sensor actually used.
# ==============================================================================
library(ggplot2); library(sf); library(patchwork); library(png)

sat_bbox  <- c(xmin = 84.90, xmax = 85.65, ymin = 27.80, ymax = 28.40)  # same window as the USGS map
event_day <- as.Date("2026-08-26")        # outburst: 26 Aug 2026, 08:37 Nepal time
sat_layers <- c(S2 = "HLS_S30_Nadir_BRDF_Adjusted_Reflectance",
                L8 = "HLS_L30_Nadir_BRDF_Adjusted_Reflectance")
sat_px        <- 1600       # image width in pixels
max_cloud     <- 0.35       # accept an image if <= 35% of pixels look like cloud
before_window <- 21         # look up to 21 days BEFORE the event
after_window  <- 21         # look up to 21 days AFTER the event

# ---- download one date/layer (cached); returns a PNG array ---------------------
gibs_image <- function(date, layer, bb = sat_bbox, px = sat_px) {
  dir.create("map_cache", showWarnings = FALSE)
  f <- file.path("map_cache", sprintf("gibs_%s_%s.png", layer, date))
  if (!file.exists(f) || file.size(f) < 500) {
    h <- round(px * (bb["ymax"] - bb["ymin"]) / (bb["xmax"] - bb["xmin"]))
    url <- sprintf(paste0("https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi?SERVICE=WMS",
                          "&REQUEST=GetMap&VERSION=1.1.1&LAYERS=%s&STYLES=&FORMAT=image/png",
                          "&SRS=EPSG:4326&BBOX=%f,%f,%f,%f&WIDTH=%d&HEIGHT=%d&TIME=%s&TRANSPARENT=FALSE"),
                   layer, bb["xmin"], bb["ymin"], bb["xmax"], bb["ymax"], px, h, format(date))
    utils::download.file(url, f, mode = "wb", quiet = TRUE)
  }
  png::readPNG(f)
}

# data_frac = share of non-black pixels; cloud_frac = share of near-white pixels
img_stats <- function(img) {
  r <- img[, , 1]; g <- img[, , 2]; b <- img[, , 3]
  c(data  = mean((r + g + b) > 0.06),
    cloud = mean(r > 0.70 & g > 0.70 & b > 0.70))
}

# scan `dates` (in order) x all layers; stop at the first clear image, else keep the clearest
find_image <- function(dates, what) {
  best <- NULL
  for (d in as.character(dates)) {
    for (nm in names(sat_layers)) {
      res <- tryCatch({
        img <- gibs_image(as.Date(d), sat_layers[[nm]])
        s <- img_stats(img)
        list(img = img, date = d, sensor = nm, data = s[["data"]], cloud = s[["cloud"]])
      }, error = function(e) NULL)
      if (is.null(res) || res$data < 0.90) next            # no pass that day (black / partial)
      message(sprintf("  %s %s: %.0f%% cloud", d, nm, 100 * res$cloud))
      if (is.null(best) || res$cloud < best$cloud) best <- res
      if (res$cloud <= max_cloud) return(res)              # clear enough: use it
    }
  }
  if (is.null(best))
    stop("No usable ", what, " imagery found in the date window. Widen before_window / after_window ",
         "or check your internet connection.")
  message("No ", what, " image under ", 100 * max_cloud, "% cloud; using the clearest (",
          best$date, ", ", round(100 * best$cloud), "% cloud).")
  best
}

message("Searching for BEFORE imagery (closest to the event first) ...")
img_before <- find_image(event_day - seq(1, before_window), "before")
message("Searching for AFTER imagery (closest to the event first) ...")
img_after  <- find_image(event_day + seq(0, after_window), "after")

# ---- annotations shared by both panels -----------------------------------------
sat_towns <- data.frame(
  name = c("Syaphru", "Trishuli Bazar", "Kathmandu"),
  lon  = c(85.3417, 85.1667, 85.3240), lat = c(28.1583, 27.9167, 27.7172))
poi <- data.frame(lon = 85.5, lat = 28.3)

# optional dark-blue river overlay: reuse the OSM cache written by 3_flood_functions.R
dark_f <- list.files("map_cache", pattern = "^water_dark_.*\\.rds$", full.names = TRUE)
dark   <- if (length(dark_f)) sf::st_transform(readRDS(dark_f[1]), 4326) else NULL

sat_panel <- function(res, prefix) {
  sensor <- c(S2 = "Sentinel-2", L8 = "Landsat")[[res$sensor]]
  p <- ggplot() +
    annotation_raster(res$img, xmin = sat_bbox["xmin"], xmax = sat_bbox["xmax"],
                      ymin = sat_bbox["ymin"], ymax = sat_bbox["ymax"], interpolate = TRUE)
  if (!is.null(dark))
    p <- p + geom_sf(data = dark, colour = "#4C7DFF", linewidth = 0.5, alpha = 0.9)  # lighter blue so it shows on imagery
  p +
    geom_point(data = sat_towns, aes(lon, lat), shape = 21, fill = "black", colour = "white", size = 2) +
    geom_label(data = sat_towns, aes(lon, lat, label = name), nudge_x = 0.04, nudge_y = 0.03,
               size = 2.8, fontface = "bold", label.size = 0.2, hjust = 0) +
    geom_point(data = poi, aes(lon, lat), shape = 4, colour = "red", size = 4, stroke = 1.5) +
    coord_sf(xlim = sat_bbox[c("xmin", "xmax")], ylim = sat_bbox[c("ymin", "ymax")], expand = FALSE) +
    labs(title = sprintf("%s: %s (%s)", prefix, res$date, sensor),
         caption = "Imagery: NASA GIBS / HLS (Sentinel-2, Landsat)") +
    theme_minimal(base_size = 9) +
    theme(axis.title = element_blank(), plot.title = element_text(face = "bold", size = 10))
}

fig_sat <- sat_panel(img_before, "Before") | sat_panel(img_after, "After")
if (interactive()) print(fig_sat)   # in the .qmd the figure is printed by the chunk itself
ggsave("nepal_flood_satellite_before_after.png", fig_sat, width = 14, height = 6.5, dpi = 200)

# ------------------------------------------------------------------------------
# If the monsoon cloud is still too heavy, ESA already published a cloud-penetrating
# shortwave-infrared before/after of this event (Landsat-9 26 Aug vs Sentinel-2 24 Aug):
# https://www.esa.int/media/nepal-glacier-collapse-and-flood-before-and-after
# Licence CC BY-SA 3.0 IGO / ESA standard; credit "contains modified Copernicus Sentinel
# data (2026) and Landsat-9 data, processed by ESA". Download the "Source File", then in the .qmd:
#   knitr::include_graphics("Nepal_glacier_collapse_and_flood_before_and_after.jpg")
# (ESA's left panel is AFTER, 26 Aug; right panel is BEFORE, 24 Aug.)
# ------------------------------------------------------------------------------

