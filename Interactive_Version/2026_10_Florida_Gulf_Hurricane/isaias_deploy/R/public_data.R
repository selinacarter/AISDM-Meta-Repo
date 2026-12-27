# PUBLIC ONLY: loads pre-binned data; never loads source/raw Facebook files.
suppressPackageStartupMessages({
  library(arrow)
  library(sf)
  library(dplyr)
})
load_public_data <- function(path='public_data') {
  needed <- c('county_public.parquet','bing_public.parquet',
              'counties_public.geojson','legend_public.rds')
  missing <- needed[!file.exists(file.path(path,needed))]
  if (length(missing)) stop('Missing sanitized public files: ',paste(missing,collapse=', '))
  county <- as.data.frame(arrow::read_parquet(file.path(path,'county_public.parquet')))
  bing <- as.data.frame(arrow::read_parquet(file.path(path,'bing_public.parquet')))
  county$datetime <- as.POSIXct(county$datetime,tz='UTC')
  bing$datetime <- as.POSIXct(bing$datetime,tz='UTC')
  county$date <- as.Date(county$datetime,tz='America/Chicago')
  bing$date <- as.Date(bing$datetime,tz='America/Chicago')
  counties <- sf::st_read(file.path(path,'counties_public.geojson'),quiet=TRUE)
  legend <- readRDS(file.path(path,'legend_public.rds'))
  list(county_df=county, scatter_df=bing, counties=counties,
       available_counties=stats::setNames(
         unique(county[c('county_geoid','county_label')])$county_geoid,
         unique(county[c('county_geoid','county_label')])$county_label),
       legend=legend)
}
