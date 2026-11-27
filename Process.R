library(future)
WORKERS <- max(1, min(3, parallel::detectCores() - 1))   # lower it if RAM is short
TARGET_D    <- 10         # pts/m² kept after random thinning (speed)
CHUNK       <- 300        # m, chunk size
BUFFER      <- 15         # m, chunk buffer (avoids edge artefacts)
RES         <- 1          # m, cell size of all rasters

area_m2  <- as.numeric(st_area(ctg))
dens_hdr <- npoints(ctg) / area_m2


frac <- min(1, TARGET_D / dens_hdr)
opt_select(ctg)       <- "xyzirnc"           # coordinates, intensity, returns, class
opt_filter(ctg)       <- paste("-drop_withheld", if (frac < 1) paste("-keep_random_fraction", round(frac, 4)))
opt_chunk_size(ctg)   <- CHUNK
opt_chunk_buffer(ctg) <- BUFFER
opt_progress(ctg)     <- TRUE
plan(multisession, workers = WORKERS)
set_lidr_threads(1)


process_chunk <- function(las, res, frac) {
  if (npoints(las) < 500) return(NULL)
  ca   <- res^2 * frac                                   # converts counts to true pts/m²
  tmpl <- pixel_metrics(las, ~list(density = length(Z)), res = res)
  fit  <- function(x) terra::crop(terra::extend(x, tmpl), tmpl)
  las  <- classify_noise(las, ivf(res = 3, n = 10))
  noise <- fit(pixel_metrics(las, ~list(noise = sum(Classification == 18L)), res = res))
  las  <- filter_poi(las, Classification != 18L & Classification != 7L)
  las  <- classify_ground(las, csf(sloop_smooth = FALSE, class_threshold = 0.3,
                                   cloth_resolution = 1, rigidness = 3L), last_returns = FALSE)
  n_ground <- sum(las$Classification == 2L)
  dsm  <- fit(rasterize_canopy(las, res = res, algorithm = p2r(0.2)))
  names(dsm) <- "dsm"
  gcnt <- fit(pixel_metrics(las, ~list(ground = sum(Classification == 2L)), res = res))
  if (n_ground < 10) {                                   # e.g. a chunk of open water only
    na  <- tmpl * NA
    out <- c(tmpl / ca, noise / ca, gcnt / ca, dsm, setNames(na, "dtm"),
             setNames(na, "h95"), setNames(na, "hmax"), setNames(na, "below"))
    return(out)
  }
  dtm  <- rasterize_terrain(las, res = res, algorithm = tin())
  nlas <- normalize_height(las, dtm)
  hm   <- fit(pixel_metrics(nlas, ~list(h95 = quantile(Z, 0.95), hmax = max(Z),
                                        below = sum(Z < -0.3)), res = res))
  dtm  <- fit(dtm); names(dtm) <- "dtm"
  c(tmpl / ca, noise / ca, gcnt / ca, dsm, dtm, hm$h95, hm$hmax, hm$below / ca)
}


## Raster generation
cat("Processing in", CHUNK, "m chunks with", WORKERS, "worker(s); thinning fraction", round(frac, 3),"\n")
R <- catalog_map(ctg, process_chunk, res = RES, frac = frac)
names(R) <- c("density", "noise", "ground", "dsm", "dtm", "h95", "hmax", "below")
terra::writeRaster(R, file.path( "pointcloud_layers_1m.tif"), overwrite = TRUE)
cat("Rasters done:", terra::ncell(R), "cells", "\n")
