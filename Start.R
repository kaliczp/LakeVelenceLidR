library(sf)

## Read trajectory
traj <- read.table("Velence_261015_f1_trajectory.txt", head = TRUE)
traj.sf <- st_as_sf(
    traj[,c("Time", "X", "Y", "Z")],
    coords = c("X", "Y"),
    crs = 23700
)
## Convert time to CEST
## GPS week start
gps_week_start <- as.POSIXct("2026-08-23 00:00:00", tz = "UTC")
flight_start <- gps_week_start + (traj[1,"Time"] - 18) # 18 leap seconds
flight_end <- gps_week_start + (traj[nrow(traj),"Time"] - 18) # 18 leap seconds
flight_end - flight_start
print(flight_start + 2*60*60, usetz = TRUE, tz = "CEST")

library(lidR)
## Read catalog
ctg <- readLAScatalog("Velence/")
plot(ctg)
lines(traj$X, traj$Y)

## Select test area
roi <- clip_circle(ctg, x = 620000, y = 209000, radius = 130)
plot(roi, bg = "white", size = 2)

## Bounding box for trajectory
trajboundaries <- sf::st_bbox(c(xmin = 620000-100, ymin = 209000-100,
                        xmax = 620000+100, ymax = 209000+100), 
                      crs = sf::st_crs(traj.sf))
# Cut trajectory for small part
traj.crop <- sf::st_crop(traj.sf, trajboundaries)

offsets <- plot(roi, color = "RGB", bg = "white", size = 4)
add_flightlines3d(offsets, traj.crop, "Z")
