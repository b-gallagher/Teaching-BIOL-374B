#> By: Brian Gallagher
#> Start date: March 31, 2025

#> Folder: ORISE Project
#> Subfolder: NRSA Fish and Habitat Data
#> Project: NRSA Fish and Habitat Data.Rproj
#> Script: FishData.R

#> The purpose of this script is to




# Install libraries -----
library(finsyncR)
library(tidyverse)
library(sf)



# Load EPA and USGS fish data -----

# Get all fish data from both USGS and EPA
allfish <- getFishData(dataType = "abun", taxonLevel = "Species", 
            agency = c("EPA", "USGS"), standardize = "none", sharedTaxa = FALSE,
            boatableStreams = TRUE) |>
  #select(-c(Luxilus.cornutus:Salvelinus.namaycush)) |>
  st_as_sf(coords = c("Longitude_dd", "Latitude_dd"), 
           crs = 4326, remove = FALSE) |>
  st_transform(crs = 5070)

# Get long format version of fish data from both USGS and EPA
allfishlong <- getFishData(dataType = "abun", taxonLevel = "Species", 
                           agency = c("EPA", "USGS"), standardize = "none", 
                           sharedTaxa = FALSE, boatableStreams = TRUE) |>
  pivot_longer(
    cols = Luxilus.cornutus:Salvelinus.namaycush,
    names_to = "Species_Agency", values_to = "Count"
  ) |>
  filter(Count > 0) |>
  st_as_sf(coords = c("Longitude_dd", "Latitude_dd"), 
           crs = 4326, remove = FALSE) |>
  st_transform(crs = 5070)

# Get long format CPUE data
cpuelong <- getFishData(dataType = "abun", taxonLevel = "Species", 
                           agency = c("EPA", "USGS"), standardize = "CPUE", 
                           sharedTaxa = FALSE, boatableStreams = TRUE) |>
  pivot_longer(
    cols = Luxilus.cornutus:Salvelinus.namaycush,
    names_to = "Species_Agency", values_to = "CPUE"
  ) |>
  filter(CPUE > 0) |>
  st_as_sf(coords = c("Longitude_dd", "Latitude_dd"), 
           crs = 4326, remove = FALSE) |>
  st_transform(crs = 5070)



# Save data as RDS files
saveRDS(allfish, file = "Counts.csv")
saveRDS(allfishlong, "Counts_long.csv")
saveRDS(cpuelong, "CPUE_long.csv")





