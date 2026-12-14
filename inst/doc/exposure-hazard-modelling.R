## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>",
                     fig.width = 6, fig.height = 4)

## ----libraries, message=FALSE-------------------------------------------------
library(spatialrisk)
library(sf)
library(terra)

## ----exposure-----------------------------------------------------------------
portfolio <- data.frame(
  exposure_id = 1:4,
  location_id = paste0("location-", 1:4),
  lon = c(6.25, 6.75, 6.25, 6.75),
  lat = c(53.75, 53.75, 53.25, 53.25),
  sum_insured = rep(100000, 4),
  currency = "EUR",
  occupancy = c("residential", "office", "retail", "residential")
)
exposure <- prepare_exposure(portfolio)
exposure

## ----quality------------------------------------------------------------------
report <- check_exposure(exposure)
report[, c("check", "severity", "n_affected", "passed")]

incomplete <- portfolio
incomplete$sum_insured[1] <- NA_real_
report <- check_exposure(incomplete)
report[!report$passed, ]

## ----hazard-------------------------------------------------------------------
r <- rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
          ymin = 53, ymax = 54, crs = "EPSG:4326")
values(r) <- c(0, 0.5, 1, 2)
names(r) <- "depth"

flood <- hazard_layer(
  r, peril = "flood", intensity_measure = "depth", unit = "m",
  scenario_id = "synthetic_flood_rp200", return_period = 200,
  source = "Synthetic illustration"
)
print(flood)

## ----read-local-file, eval=FALSE----------------------------------------------
# flood <- read_hazard(
#   "flood_depth_rp200.tif", peril = "flood", intensity_measure = "depth",
#   unit = "m", return_period = 200
# )

## ----extraction---------------------------------------------------------------
result <- exposure |>
  add_hazard_intensity(flood, output_col = "flood_depth")

st_drop_geometry(result)[, c("exposure_id", "sum_insured", "flood_depth")]
stopifnot(identical(as.numeric(result$flood_depth), c(0, 0.5, 1, 2)))
stopifnot(sum(result$sum_insured) == 400000)

## ----layers-------------------------------------------------------------------
stack <- c(r, r * 10)
names(stack) <- c("depth", "alternative")
alternative <- add_hazard_intensity(exposure, stack,
                                    output_col = "alternative_depth",
                                    layer = "alternative")
alternative$alternative_depth

## ----projected----------------------------------------------------------------
projected <- st_transform(exposure, 28992)
projected_result <- projected |>
  prepare_exposure() |>
  add_hazard_intensity(flood, output_col = "flood_depth")
stopifnot(st_crs(projected_result) == st_crs(projected))
projected_result$flood_depth

## ----zones--------------------------------------------------------------------
zone_rectangle <- function(xmin, xmax) {
  st_as_sfc(st_bbox(c(xmin = xmin, xmax = xmax, ymin = 53, ymax = 54),
                     crs = st_crs(4326)))
}
zones <- st_sf(code = c("001", "002"),
               geometry = c(zone_rectangle(6, 6.5), zone_rectangle(6.5, 7)))
result <- result |>
  add_risk_zone(zones, zone_id = "code", output_col = "reporting_zone")
result$reporting_zone

## ----hazard-map, dev.args=list(bg="white"), fig.cap="Synthetic flood depth in metres and exposure locations."----
plot(r, col = hcl.colors(20, "Blues 3", rev = TRUE),
     main = "Flood hazard and exposure locations")
plot(st_geometry(zones), add = TRUE, border = "grey40", lwd = 1)
plot(st_geometry(result), add = TRUE, pch = 21, bg = "white", cex = 1.2)
text(result$lon, result$lat, labels = result$exposure_id, pos = 3, cex = 0.8,
     col = ifelse(result$flood_depth >= 1, "white", "black"))

## ----aggregation--------------------------------------------------------------
zone_totals <- summarise_points_by_polygon(zones, result, "sum_insured",
                                           outside = "ignore")
st_drop_geometry(zone_totals)

## ----interactive, eval=FALSE--------------------------------------------------
# map_points(result, value = "flood_depth")

## ----multiple-hazards---------------------------------------------------------
hail <- hazard_layer(r * 10, "hail", "diameter", "mm",
                      source = "Synthetic illustration")
windstorm <- hazard_layer(r * 20, "windstorm", "gust", "m/s",
                           source = "Synthetic illustration")
multi_hazard <- result |>
  add_hazard_intensity(hail, output_col = "hail_diameter") |>
  add_hazard_intensity(windstorm, output_col = "wind_speed")
st_drop_geometry(multi_hazard)[, c("exposure_id", "flood_depth", "hail_diameter", "wind_speed")]

