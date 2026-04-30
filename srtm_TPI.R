# # ============================================
# # QUICK TERRAIN ANALYSIS: SLOPE-NISHABLIK, ASPECT-TOMON, TPI
# # ============================================
# 
# library(terra)
# library(sf)
# 
# # ============================================
# # SET PATHS-Ishchi direktoriyani ko'rsatish
# # ============================================
# 
# # Input files-kerakli fayllar
# srtm <- "D:\\fotogrammetriya\\RS\\rst\\srtm30m.tif"
# aoi <- "D:\\fotogrammetriya\\RS\\shp\\aoi84.shp"
# base_dir <- "D:\\fotogrammetriya\\RS"
# shp <- file.path(base_dir, "shp")
# rst <- file.path(base_dir, "rst")
# 
# # --- 2. LOAD SHAPEFILES ---
# tuman <- st_read(file.path(shp, "Districts.shp"), quiet = TRUE)
# amudaryo <- st_read(file.path(shp, "AmudaryoUTM41.shp"), quiet = TRUE)
# quduq <- st_read(file.path(shp, "gwt1922utm.shp"), quiet = TRUE)
# 
# # Output directory-chiqish fayllarri ya'ni natijalar
# output_dir <- "D:\\fotogrammetriya\\RS\\TOPO"
# if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
# 
# # Output files-Natijada yaratiladigan xaritalar
# dem_output <- file.path(output_dir, "DEM_Khorazm.tif")
# slope_output <- file.path(output_dir, "Slope_Daraja.tif")
# aspect_output <- file.path(output_dir, "Aspect_Daraja.tif")
# tpi_500m_output <- file.path(output_dir, "TPI_500m.tif")
# 
# # ============================================
# # STEP 1: LOAD AND CLIP SRTM-srtm yuklanadi va xorazm chegarasi bo'yicha kesiladi
# # ============================================
# 
# cat("Step 1: Loading and clipping SRTM...\n")
# 
# # Load SRTM - SRTM ni yuklash
# dem <- rast(srtm) # DEM = DIGITAL ELEVATION MODEL - RELEFNING RAQAMLI MODELI
# cat("  Original SRTM resolution:", res(dem), "degrees\n")
# 
# # Load AOI and clip - SRTM ni AOI BILAN KESISH
# aoi <- vect(aoi)
# dem_clipped <- crop(dem, aoi, mask = TRUE)
# plot(dem_clipped)
# # Save clipped DEM - clipped DEM srtm faylini saqlash
# writeRaster(dem_clipped, dem_output, overwrite = TRUE)
# cat("✓ Clipped DEM saved:", dem_output, "\n")
# 
# # ============================================
# # STEP 2: CALCULATE SLOPE (IN DEGREES) - Nishablikni hisoblash
# # ============================================
# 
# cat("\nStep 2: Calculating slope...\n")
# 
# # Calculate slope (in degrees)-nishablikni daraja birligida hisoblash
# slope_deg <- terrain(dem_clipped, v = "slope", unit = "degrees")
# plot(slope_deg)
# # Check slope values-Nishablik darajasi statistikasi
# cat("  Slope range:", minmax(slope_deg), "degrees\n")
# cat("  Mean slope:", global(slope_deg, "mean", na.rm = TRUE)[1,1], "degrees\n")
# 
# # Save slope-Nishablik xaritasini saqlash
# writeRaster(slope_deg, slope_output, overwrite = TRUE)
# cat("✓ Slope saved:", slope_output, "\n")
# 
# # ============================================
# # STEP 3: CALCULATE ASPECT (IN DEGREES)-Nishablik tomonlarini hisoblash
# # ============================================
# 
# cat("\nStep 3: Calculating aspect...\n")
# 
# # Calculate aspect (0-360 degrees, 0=North, 90=East, 180=South, 270=West)
# aspect_deg <- terrain(dem_clipped, v = "aspect", unit = "degrees")
# plot(aspect_deg)
# # Check aspect values-statistik tekshirish
# cat("  Aspect range:", minmax(aspect_deg), "degrees\n")
# 
# # Save aspect-saqlash
# writeRaster(aspect_deg, aspect_output, overwrite = TRUE)
# cat("✓ Aspect saved:", aspect_output, "\n")
# 
# # ============================================
# # STEP 4: CALCULATE TPI (500m RADIUS)-Topografik joylashuv indeksi
# # ============================================
# 
# cat("\nStep 4: Calculating TPI...\n")
#  # Function for quick TPI calculation-TPI hisoblash funksiyasi
#   calculate_tpi_quick <- function(dem, radius_meters = 500) {
#     # Estimate cell size in meters (SRTM is ~30m at equator, ~25m at 41°N)
#     lat_center <- mean(ext(dem)[3:4])  # Average latitude
#     cell_size_m <- 30 * cos(lat_center * pi/180)  # Approximate
#     
#     # Convert radius to cells
#     radius_cells <- round(radius_meters / cell_size_m)
#     if (radius_cells < 1) radius_cells <- 1
#     
#     window_size <- radius_cells * 2 + 1
#     
#     cat("  Window size:", window_size, "x", window_size, "cells\n")
#     cat("  Approx. cell size:", round(cell_size_m, 1), "m\n")
#     
#     # Create circular window
#     w <- matrix(0, window_size, window_size)
#     center <- radius_cells + 1
#     
#     for (i in 1:window_size) {
#       for (j in 1:window_size) {
#         if (sqrt((i-center)^2 + (j-center)^2) <= radius_cells) {
#           w[i,j] <- 1
#         }
#       }
#     }
#     w <- w / sum(w)
#     
#     # Calculate TPI
#     focal_mean <- focal(dem, w = w, fun = mean, na.rm = TRUE)
#     tpi <- dem - focal_mean
#     
#     return(tpi)
#   }
# 
# # Calculate TPI-TPI hisoblash
# tpi_500m <- calculate_tpi_quick(dem_clipped, 500)
# plot(tpi_500m)
# # Save TPI
# writeRaster(tpi_500m, tpi_500m_output, overwrite = TRUE)
# cat("✓ TPI saved:", tpi_500m_output, "\n")
# 
# # ============================================
# # STEP 5: VISUALIZE RESULTS WITH OVERLAYS-Natijalarni kartografik tasvirlash
# # ============================================
# 
# cat("\nStep 5: Creating visualization with district boundaries and river...\n")
# 
# # 1. Load the vector layers (Update these paths to your actual file locations)
# districts <- st_read(file.path(shp, "DistrictsUTM41.shp")) %>% st_transform(crs(dem_clipped))
# amudaryo  <- st_read(file.path(shp, "AmudaryoUTM41.shp")) %>% st_transform(crs(dem_clipped))
# 
# # Set up 2x2 plot layout
# par(mfrow = c(2, 2), mar = c(2, 2, 3, 4))
# 
# # Function to add overlays to each plot to keep code clean
# add_overlays <- function() {
#   plot(st_geometry(amudaryo), col = "blue", border = "cyan", add = TRUE)
#   plot(st_geometry(districts), border = "black", lwd = 0.5, add = TRUE)
# }
# 
# # --- Plot 1: DEM ---
# plot(dem_clipped, 
#      main = "DEM (80 - 120 m)",
#      col = terrain.colors(100),
#      range = c(80, 120), 
#      axes = FALSE,
#      plg = list(title = "m"))
# add_overlays()
# 
# # --- Plot 2: Slope ---
# plot(slope_deg,
#      main = "Slope (Degrees)",
#      col = hcl.colors(100, "YlOrRd"),
#      axes = FALSE,
#      plg = list(title = "deg"))
# add_overlays()
# 
# # --- Plot 3: Aspect ---
# plot(aspect_deg,
#      main = "Aspect (0-360°)",
#      col = hcl.colors(100, "Spectral"),
#      range = c(0, 360),
#      axes = FALSE,
#      plg = list(title = "deg"))
# add_overlays()
# 
# # --- Plot 4: TPI ---
# t_limit <- max(abs(minmax(tpi_500m)))
# plot(tpi_500m,
#      main = "TPI (Local Relief)",
#      col = hcl.colors(100, "RdBu"),
#      range = c(-t_limit, t_limit),
#      axes = FALSE,
#      plg = list(title = "rel"))
# add_overlays()
# 
# # Reset layout
# par(mfrow = c(1, 1))
# 
# # ============================================
# # STEP 6: SUMMARY STATISTICS-Statistik
# # ============================================
# 
# cat("\n" , rep("=", 60), "\n", sep = "")
# cat("TERRAIN ANALYSIS SUMMARY\n")
# cat(rep("=", 60), "\n")
# 
# cat("\n1. ELEVATION (DEM):\n")
# elev_vals <- values(dem_clipped)
# cat("   Min:", round(min(elev_vals, na.rm = TRUE), 1), "m\n")
# cat("   Max:", round(max(elev_vals, na.rm = TRUE), 1), "m\n")
# cat("   Mean:", round(mean(elev_vals, na.rm = TRUE), 1), "m\n")
# cat("   SD:", round(sd(elev_vals, na.rm = TRUE), 1), "m\n")
# 
# cat("\n2. SLOPE:\n")
# slope_vals <- values(slope_deg)
# cat("   Min:", round(min(slope_vals, na.rm = TRUE), 1), "°\n")
# cat("   Max:", round(max(slope_vals, na.rm = TRUE), 1), "°\n")
# cat("   Mean:", round(mean(slope_vals, na.rm = TRUE), 1), "°\n")
# cat("   SD:", round(sd(slope_vals, na.rm = TRUE), 1), "°\n")
#  # Slope classification
#   flat <- sum(slope_vals < 2, na.rm = TRUE)
# gentle <- sum(slope_vals >= 2 & slope_vals < 5, na.rm = TRUE)
# moderate <- sum(slope_vals >= 5 & slope_vals < 10, na.rm = TRUE)
# steep <- sum(slope_vals >= 10 & slope_vals < 20, na.rm = TRUE)
# very_steep <- sum(slope_vals >= 20, na.rm = TRUE)
# total <- sum(!is.na(slope_vals))
# 
# cat("\n   Slope Classes:\n")
# cat("   • Flat (0-2°):", round(flat/total*100, 1), "%\n")
# cat("   • Gentle (2-5°):", round(gentle/total*100, 1), "%\n")
# cat("   • Moderate (5-10°):", round(moderate/total*100, 1), "%\n")
# cat("   • Steep (10-20°):", round(steep/total*100, 1), "%\n")
# cat("   • Very Steep (>20°):", round(very_steep/total*100, 1), "%\n")
# 
# cat("\n3. ASPECT:\n")
# aspect_vals <- values(aspect_deg)
# # Convert to cardinal directions
# north <- sum(aspect_vals >= 0 & aspect_vals < 22.5, na.rm = TRUE) + 
#   sum(aspect_vals >= 337.5 & aspect_vals <= 360, na.rm = TRUE)
# northeast <- sum(aspect_vals >= 22.5 & aspect_vals < 67.5, na.rm = TRUE)
# east <- sum(aspect_vals >= 67.5 & aspect_vals < 112.5, na.rm = TRUE)
# southeast <- sum(aspect_vals >= 112.5 & aspect_vals < 157.5, na.rm = TRUE)
# south <- sum(aspect_vals >= 157.5 & aspect_vals < 202.5, na.rm = TRUE)
# southwest <- sum(aspect_vals >= 202.5 & aspect_vals < 247.5, na.rm = TRUE)
# west <- sum(aspect_vals >= 247.5 & aspect_vals < 292.5, na.rm = TRUE)
# northwest <- sum(aspect_vals >= 292.5 & aspect_vals < 337.5, na.rm = TRUE)
# 
# cat("   Cardinal Directions:\n")
# cat("   • North:", round(north/total*100, 1), "%\n")
# cat("   • Northeast:", round(northeast/total*100, 1), "%\n")
# cat("   • East:", round(east/total*100, 1), "%\n")
# cat("   • Southeast:", round(southeast/total*100, 1), "%\n")
# cat("   • South:", round(south/total*100, 1), "%\n")
# cat("   • Southwest:", round(southwest/total*100, 1), "%\n")
# cat("   • West:", round(west/total*100, 1), "%\n")
# cat("   • Northwest:", round(northwest/total*100, 1), "%\n")
# 
# cat("\n4. TOPOGRAPHIC POSITION INDEX (TPI):\n")
# tpi_vals <- values(tpi_500m)
# cat("   Min:", round(min(tpi_vals, na.rm = TRUE), 1), "m\n")
# cat("   Max:", round(max(tpi_vals, na.rm = TRUE), 1), "m\n")
# cat("   Mean:", round(mean(tpi_vals, na.rm = TRUE), 2), "m\n")
# cat("   SD:", round(sd(tpi_vals, na.rm = TRUE), 2), "m\n")
# 
# # TPI classification (Weiss, 2001)
# tpi_sd <- sd(tpi_vals, na.rm = TRUE)
# ridge <- sum(tpi_vals > tpi_sd, na.rm = TRUE)
# upper_slope <- sum(tpi_vals > 0.5*tpi_sd & tpi_vals <= tpi_sd, na.rm = TRUE)
# mid_slope <- sum(tpi_vals >= -0.5*tpi_sd & tpi_vals <= 0.5*tpi_sd, na.rm = TRUE)
# lower_slope <- sum(tpi_vals >= -tpi_sd & tpi_vals < -0.5*tpi_sd, na.rm = TRUE)
# valley <- sum(tpi_vals < -tpi_sd, na.rm = TRUE)
# 
# cat("\n   Landform Classes (Weiss 2001):\n")
# cat("   • Ridges:", round(ridge/total*100, 1), "%\n")
# cat("   • Upper Slopes:", round(upper_slope/total*100, 1), "%\n")
# cat("   • Mid Slopes:", round(mid_slope/total*100, 1), "%\n")
# cat("   • Lower Slopes:", round(lower_slope/total*100, 1), "%\n")
# cat("   • Valleys:", round(valley/total*100, 1), "%\n")
# 
# # ============================================
# # STEP 7: EXPORT RESULTS TABLE
# # ============================================
# 
# cat("\nStep 7: Exporting results table...\n")
# 
# # Create summary table
# summary_table <- data.frame(
#   Variable = c("Elevation (m)", "Slope (°)", "Aspect (°)", "TPI (m)"),
#   Min = c(round(min(elev_vals, na.rm = TRUE), 1),
#           round(min(slope_vals, na.rm = TRUE), 1),
#           round(min(aspect_vals, na.rm = TRUE), 1),
#           round(min(tpi_vals, na.rm = TRUE), 2)),
#   Max = c(round(max(elev_vals, na.rm = TRUE), 1),
#           round(max(slope_vals, na.rm = TRUE), 1),
#           round(max(aspect_vals, na.rm = TRUE), 1),
#           round(max(tpi_vals, na.rm = TRUE), 2)),
#   Mean = c(round(mean(elev_vals, na.rm = TRUE), 1),
#            round(mean(slope_vals, na.rm = TRUE), 1),
#            round(mean(aspect_vals, na.rm = TRUE), 1),
#            round(mean(tpi_vals, na.rm = TRUE), 2)),
#   SD = c(round(sd(elev_vals, na.rm = TRUE), 1),
#          round(sd(slope_vals, na.rm = TRUE), 1),
#          round(sd(aspect_vals, na.rm = TRUE), 1),
#          round(sd(tpi_vals, na.rm = TRUE), 2))
# )
# # Print table
#   print(summary_table)
# 
# # Save as CSV
# csv_output <- file.path(output_dir, "Terrain_Statistics.csv")
# write.csv(summary_table, csv_output, row.names = FALSE)
# cat("✓ Statistics saved:", csv_output, "\n")
# 
# # ============================================
# # COMPLETION
# # ============================================
# 
# cat("\n" , rep("=", 60), "\n", sep = "")
# cat("✅ TERRAIN ANALYSIS COMPLETE!\n")
# cat(rep("=", 60), "\n")
# 
# cat("\nOutput files created in:", output_dir, "\n")
# cat("\n1. DEM_Clipped.tif - Clipped elevation model\n")
# cat("2. Slope_Degrees.tif - Slope in degrees\n")
# cat("3. Aspect_Degrees.tif - Aspect (0-360°)\n")
# cat("4. TPI_500m.tif - Topographic Position Index\n")
# cat("5. Terrain_Statistics.csv - Summary statistics\n")
# 
# cat("\n📊 Key findings:\n")
# cat("• Average elevation:", round(mean(elev_vals, na.rm = TRUE), 0), "m\n")
# cat("• Average slope:", round(mean(slope_vals, na.rm = TRUE), 1), "degrees\n")
# cat("• Dominant aspect:", which.max(c(north, northeast, east, southeast, 
#                                       south, southwest, west, northwest)), "\n")
# cat("• Terrain roughness (TPI SD):", round(sd(tpi_vals, na.rm = TRUE), 2), "m\n")
# 
# cat("\n📍 Ready for further analysis!\n")
# 

# 1. Kerakli kutubxonalarni yuklash
# Agar bular o'rnatilmagan bo'lsa: install.packages(c("raster", "sf", "ggplot2", "tmap", "terra"))
update.packages(ask=FALSE)
library(raster)
library(sf)
library(ggplot2)
library(tmap)
library(terra)
library(dplyr)
#install.packages("tidyterra")
library(tidyterra)


# 2. Fayl manzillarini belgilash
shp_path <- "D:/001.GIS/231gkk.Jumaniyoz/AcademicYear 2021_2022/vector/"
srtm_path <- "D:/fotogrammetriya/RS/rst/srtm30m.tif" # Fayl kengaytmasi .tif deb hisoblandi

# 3. Ma'lumotlarni o'qish
srtm <- rast(srtm_path)
tumanlar <- st_read(paste0(shp_path, "Tumanlar.shp"))
suvlar <- st_read(paste0(shp_path, "Асосий Ирригация тармоклари.shp"))
quduqlar <- st_read(paste0(shp_path, "Кудук2.shp"))
amudaryo <- st_read(paste0(shp_path, "Амударё дарёси.shp"))

# Koordinatalarni moslashtirish (SRTM bilan bir xil qilish)
tumanlar <- st_transform(tumanlar, crs(srtm))
suvlar <- st_transform(suvlar, crs(srtm))
quduqlar <- st_transform(quduqlar, crs(srtm))

# --- KARTALARNI YARATISH ---

# KARTA 1: Gipsometrik karta (Balandliklar tahlili)
map1 <- tm_shape(srtm) +
  tm_raster(palette = terrain.colors(10), title = "Balandlik (m)") +
  tm_shape(tumanlar) + tm_borders(col = "black") +
  tm_layout(main.title = "Hazorasp relyef balandligi")

# KARTA 2: Qiyalik kartasi (Suv oqish tezligi uchun)
slope <- terrain(srtm, v = "slope", unit = "degrees")
map2 <- tm_shape(slope) +
  tm_raster(palette = "YlOrRd", title = "Qiyalik (gradus)") +
  tm_shape(suvlar) + tm_lines(col = "blue") +
  tm_layout(main.title = "Relyef qiyaligi va suv tarmoqlari")

# KARTA 3: Hillshade (Soyali relyef - mikrorelyefni ko'rish uchun)
aspect <- terrain(srtm, v = "aspect")
hillshade <- shade(slope * pi/180, aspect * pi/180)
map3 <- tm_shape(hillshade) +
  tm_raster(palette = "-Greys", alpha = 0.5, legend.show = FALSE) +
  tm_shape(tumanlar) + tm_borders() +
  tm_layout(main.title = "Hazorasp mikro-relyef tahlili")

# KARTA 4: Gidrologik bog'liqlik (Quduqlar va Suv resurslari)

map4 <- ggplot() +
  geom_spatraster(data = srtm) +
  scale_fill_terrain_c() +
  geom_sf(data = suvlar, color = "cyan") +
  geom_sf(data = quduqlar, color = "red", size = 1) +
  labs(title = "Suv resurslari va quduqlarning relyefdagi o'rni") +
  theme_minimal()

# KARTA 5: Suv to'planish zonalari (Pastliklar)
# Balandlik 100 metrdan past joylarni ajratib ko'rsatish (Xorazm uchun)
map5 <- tm_shape(srtm) +
  tm_raster(palette = "RdYlBu", midpoint = NA, title = "Suv to'planish zonalari") +
  tm_shape(quduqlar) + tm_dots(col = "darkblue") +
  tm_layout(main.title = "Pastliklar va sizot suvlari tahlili")

# Kartalarni ko'rish
print(map1)
print(map2)
print(map3)
print(map4)
print(map5)
