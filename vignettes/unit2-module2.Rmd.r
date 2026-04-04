# Load all required libraries
library(terra)
library(sf)
library(dplyr)
library(readr)
library(ggplot2)
library(geodata)
library(tidyterra)
library(sdadata)

bioclim <- rast(system.file("extdata/bioclim.tif", package = "sdadata"))

districts <- system.file("extdata/districts.geojson", package = "sdadata") %>%
  st_read() %>%
  mutate(ID = 1:nrow(.))

species <- system.file("extdata/species.csv", package = "sdadata") %>%
  read_csv(show_col_types = FALSE)

districts_ss <- districts[c(40, 95, 73, 145), ]


r <- rast(ext(districts_ss), resolution = 0.1, 
          crs = st_crs(districts_ss)$wkt)


set.seed(1)
rsamp <- r
values(rsamp) <- sample(10:50, ncell(r), replace = TRUE)


set.seed(1)
rrandn <- r
values(rrandn) <- rnorm(ncell(r), mean = 30, sd = 5)


s <- c(rsamp, rrandn)
s <- mask(s, vect(districts_ss))
plot_noaxes(s)


s2_1d <- disagg(s[[1]], fact = 4, method = "bilinear")


s2_1gt35 <- s2_1d > 35


s2_1gt35[s2_1gt35 == 0] <- NA


s2poly <- as.polygons(s2_1gt35) %>% st_as_sf()


plot(s2_1d)
plot(st_geometry(s2poly), add = TRUE, border = "red")


tzar <- rast(ext(districts), resolution = 0.5,
             crs = st_crs(districts)$wkt)
values(tzar) <- 1


species_sf <- species %>%
  st_as_sf(coords = c("x", "y"), crs = 4326)


speciesr <- rasterize(vect(species_sf), tzar, fun = "count")


speciesr <- mask(speciesr, vect(districts))
plot_noaxes(speciesr, ext = ext(districts))
plot(st_geometry(districts), add = TRUE, col = "grey", 
     border = NA)


speciesrpts <- as.points(speciesr) %>% st_as_sf()


tzar <- rast(ext(districts), resolution = 0.05,
             crs = st_crs(districts)$wkt)


dist_to_species <- distance(tzar, vect(speciesrpts))


dist_to_species <- mask(dist_to_species, vect(districts))


plot_noaxes(dist_to_species / 1000)
plot(st_geometry(speciesrpts), add = TRUE, 
     pch = 16, col = "black")


tavg <- worldclim_country(country = "TZA", var = "tavg", 
                          res = 2.5, path = tempdir())


tzatmean <- mean(tavg)


tzatmean <- mask(tzatmean, vect(districts))


plot(tzatmean)


trng <- global(tzatmean, range, na.rm = TRUE)
cuts <- c(floor(trng[1, 1]), 20, 24, ceiling(trng[1, 2]))


rcl <- matrix(c(cuts[1], cuts[2], 1,
                cuts[2], cuts[3], 2,
                cuts[3], cuts[4], 3), 
              ncol = 3, byrow = TRUE)


tzatclass <- classify(tzatmean, rcl)


ggplot() +
  geom_spatraster(data = as.factor(tzatclass)) +
  scale_fill_manual(
    values = c("1" = "blue", "2" = "yellow2", "3" = "red"),
    labels = c("Low (<20°C)", "Medium (20-24°C)", "High (>24°C)"),
    name = "Temperature"
  ) +
  theme_bw()


precip <- bioclim[["bio12"]]


precip <- resample(precip, tzatclass)


z <- zonal(precip, tzatclass, fun = "mean", na.rm = TRUE)


tzaprecz <- subst(tzatclass, 
                  from = z[, 1], 
                  to = z[, 2])


ggplot() +
  geom_spatraster(data = as.factor(tzaprecz)) +
  scale_fill_manual(
    values = c("1" = "yellow2", "2" = "green3", "3" = "blue"),
    labels = round(z$bio12),
    name = "Precipitation (mm)"
  ) +
  theme_bw()


dem <- elevation_30s(country = "TZA", path = tempdir())


dem5 <- aggregate(dem, fact = 5)


aspect <- terrain(dem5, v = "aspect", unit = "degrees")


west <- aspect > 247.5 & aspect < 292.5
east <- aspect > 67.5 & aspect < 112.5


aspect_stack <- c(aspect, west, east)
plot_noaxes(aspect_stack, 
            main = c("Aspect", "West", "East"))


west[west == 0] <- NA
east[east == 0] <- NA


set.seed(1)
westpts <- spatSample(west, size = 100, 
                      na.rm = TRUE, xy = TRUE) %>%
  st_as_sf(coords = c("x", "y"), crs = 4326)

set.seed(1)
eastpts <- spatSample(east, size = 100, 
                      na.rm = TRUE, xy = TRUE) %>%
  st_as_sf(coords = c("x", "y"), crs = 4326)


temp_stats <- bind_rows(
  tibble(temp = terra::extract(tzatmean, westpts)[, 2], 
         dat = "West"),
  tibble(temp = terra::extract(tzatmean, eastpts)[, 2], 
         dat = "East")
) %>% na.omit()


ggplot(temp_stats, aes(x = dat, y = temp, fill = dat)) +
  geom_boxplot() +
  labs(x = "Aspect", y = "Temperature (°C)",
       title = "Temperature by Slope Aspect") +
  theme_bw()

library(gstat)


roads <- st_read(system.file("extdata/roads.geojson", 
                             package = "sdadata"), quiet = TRUE)
dcent <- st_centroid(districts) %>%
  st_transform(crs = st_crs(roads))


tzatmeanalb <- project(tzatmean, st_crs(roads)$wkt, 
                       res = 5000, method = "bilinear")


dcent <- dcent %>%
  mutate(temp = terra::extract(tzatmeanalb, 
                               vect(dcent))[, 2])


dcent <- bind_cols(
  dcent %>% data.frame %>% 
    dplyr::select(-geometry) %>% as_tibble,
  st_coordinates(dcent) %>% as_tibble
) %>% rename(x = X, y = Y)


idw <- gstat(formula = temp ~ 1,
             locations = ~x + y,
             data = dcent,
             nmax = 5, set = list(idp = 2))


tzatidw <- interpolate(tzatmeanalb, idw)
tzatidw <- mask(tzatidw$var1.pred, tzatmeanalb)


plot_noaxes(c(tzatmeanalb, tzatidw),
            main = c("Real Temperature", "IDW Temperature"))

