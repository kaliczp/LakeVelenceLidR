library(terra)

# Load raster
r <- rast("pointcloud_layers_1m.tif")

# Check raster
print(r)

## Remove higher than 140 m values
r$dsm[r$dsm > 140] <- NA

pdf("eredmeny.pdf", width = 15/2.54, height = 14/2.54)
par(mfrow = c(2,2))
## Plot density
plot(r$density, main = "Pontsűrűség")
## Plot DSM
plot(r$dsm, main = "DSM")
## Plot DTM
plot(r$dtm, main = "DTM")
## Plot normaised model
plot(r$dsm - r$dtm, main = "DSM-DTM")
dev.off()

hist(r$dsm - r$dtm)
median(r$dsm - r$dtm)
