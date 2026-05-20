#> By: Brian Gallagher
#> Date: April 23, 2026
#> Folder: C:\Users\gallagherb\Desktop\Teaching\BIOL_374B\data
#> Project: BIOL_374B.prj
#> Script: 02-final-project-data.R

#> The purpose of this script is to create a dataset with information about
#> dams for the final project in BIOL-374-B.
#> Our research question focuses on longnose sucker (Catostomus catostomus), 
#> so we will use StreamCatTools to obtain data at COMIDs where the species
#> was observed. For comparison, we will also try to pull data from all NRSA
#> sites within the HUC2s where the species was observed.



# Setup -----

# Load packages
library(tidyverse)
library(here)
library(sf)
library(StreamCatTools)

# Use here package to confirm relative file paths
here::i_am("data/02-final-project-data.R")
#> NOTE: here() starts at C:/Users/gallagherb/Desktop/Teaching/BIOL_374B

# Set the black and white theme as default in ggplot2
theme_set(theme_bw())

# Turn off scientific notation
options(scipen = 999)



# Load datasets -----

# Load sf object for US states from Canvas
states <- read_rds(here("data", "sf-states.RDS"))

# Load sf object for HUC2 boundaries from Canvas
huc2 <- read_rds(here("data", "sf-huc2.RDS"))

# Load fish dataset from Canvas and convert it to an sf object
fishdata <- read_rds(here("data", "fish-data.RDS")) |>
  # First, convert lat/lon to CRS 4326 in units of degrees
  st_as_sf(coords = c("Longitude_dd", "Latitude_dd"), 
           crs = 4326, remove = FALSE) |>
  # Second, convert to CRS 9311 in units of meters
  st_transform(crs = 5070)



# Longnose sucker dataset -----

# Create dataset just for longnose sucker (Catostomus catostomus)
suckerdata <- fishdata |>
  filter(CommonName == "Longnose sucker")

# Print and summarize dataset
suckerdata
glimpse(suckerdata)
#> NOTE: 164 rows and 30 columns, including sf geometry

# View distribution of raw species counts
ggplot(data = suckerdata, aes(x = Count)) +
  geom_histogram() +
  ggtitle("Longnose sucker - raw counts")
#> NOTE: Counts are very skewed, with mostly low counts plus one site each with
#> ~500 and ~1500 individuals

# View distribution of log-tranformed species counts
ggplot(data = suckerdata, aes(x = Count)) +
  geom_histogram() +
  scale_x_log10() +
  annotation_logticks(sides = "b") +
  ggtitle("Longnose sucker - log10 counts")
#> Still skewed, but usable!



# Distribution and habitat -----

# Map distribution at sites
ggplot() +
  geom_sf(data = states, fill = "khaki", color = "grey") +
  geom_sf(data = huc2, fill = NA, color = "darkorange", 
          alpha = 0.4, linetype = "dashed", linewidth = 0.7) +
  geom_sf(data = suckerdata, color = "firebrick") +
  ggtitle("Longnose sucker - site occurences")

# Create dataset with habitat data for all unique sites
habdata <- fishdata |>
  slice_head(n = 1, by = SiteNumber) |>
  select(-c(CommonName:Type))

# Make density plot comparing widths in suckerdata vs habdata
ggplot() +
  geom_density(data = habdata, aes(x = Width_m), fill = "grey50") +
  geom_density(data = suckerdata, aes(x = Width_m),
               fill = "orange", alpha = 0.5) +
  scale_x_log10() +
  ggtitle("Longnose sucker - Wetted width (mm)")
#> NOTE: Species seems to prefer medium-sized streams 10-100m wide

# Make density plot comparing slopes in suckerdata vs habdata
ggplot() +
  geom_density(data = habdata, aes(x = Slope_pct), fill = "grey50") +
  geom_density(data = suckerdata, aes(x = Slope_pct),
               fill = "lightblue", alpha = 0.5) +
  scale_x_log10() +
  ggtitle("Longnose sucker - Slope (%)")
#> NOTE: Species seems to prefer intermediate slopes from 0.1-2%

# Make density plot comparing sediment diameter in suckerdata vs habdata
ggplot() +
  geom_density(data = habdata, aes(x = Diameter_mm), fill = "grey50") +
  geom_density(data = suckerdata, aes(x = Diameter_mm),
               fill = "tan", alpha = 0.5) +
  scale_x_log10() +
  ggtitle("Longnose sucker - Substrate diameter (mm)")
#> NOTE: Species seems to prefer coarse substrates 10-1000mm

# Make density plot comparing sediment diameter in suckerdata vs habdata
ggplot() +
  geom_density(data = habdata, aes(x = WoodyCover), fill = "grey50") +
  geom_density(data = suckerdata, aes(x = WoodyCover),
               fill = "forestgreen", alpha = 0.5) +
  scale_x_log10() +
  ggtitle("Longnose sucker - Woody cover")
#> NOTE: Species seems to prefer relatively low woody cover

#> Overall, longnose suckers are disproportionately found at sites in
#> medium-sized rivers with intermediate slopes, coarse substrates, and low
#> woody riparian cover. This fits its general description as a fish that is
#> "found in clear, cold, deep water of lakes and tributary streams" according
#> to FishBase (https://www.fishbase.se/summary/Catostomus-catostomus.html).
#> 
#> This also matches its distribution, which seems to be in more mountainous
#> areas of the western and northeastern US. This does not include the majority
#> of its range, which extends into Canada, Alaska, and Siberia according to
#> NAS (https://nas.er.usgs.gov/queries/factsheet.aspx?SpeciesID=345)



# StreamCat data -----

# Look at all unique HUC2s where species occurs
suckerdata |>
  st_drop_geometry() |>
  count(HUC2)
#> NOTE: In HUCs 01 (New England), 02 (Mid-Atlantic), 04 (Great Lakes), 
#> 10 (Missouri), 14 (Upper Colorado), and 17 (Pacific Northwest). Most obs
#> are in the Missouri (n = 109) and New England (n = 33)

# Create list of unique HUC8s with native longnose suckers (n = 6)
sucker_hucs <- fishdata |>
  st_drop_geometry() |>
  filter(CommonName == "Longnose sucker", Status == "Native") |>
  select(HUC8) |>
  unique() |>
  pull()

# Create list of unique COMIDs for longnose sucker observations (n = 103)
sucker_comids <- suckerdata |>
  st_drop_geometry() |>
  select(COMID) |>
  unique() |>
  pull()

# Create list of unique COMIDs in all HUC8s with longnose sucker (n = 253)
sucker_range_comids <- fishdata |>
  filter(HUC8 %in% sucker_hucs) |>
  st_drop_geometry() |>
  select(COMID) |>
  unique() |>
  pull()

# Use StreamCat to get dam density for longnose sucker observations
sc_sucker <- sc_get_data(metric = 'NABD_Dens', aoi = 'cat,ws', 
                         comid = sucker_comids, showAreaSqKm = TRUE) |>
  # Rename variables so they are uppercase
  rename(COMID = comid)

# Use StreamCat to get dam density for all COMIDs in longnose sucker range
sc_range <- sc_get_data(metric = 'NABD_Dens', aoi = 'cat,ws', 
                        comid = sucker_range_comids, showAreaSqKm = TRUE) |>
  # Rename variables so they are uppercase
  rename(COMID = comid)



# Inspect StreamCat data

# View distribution of catchment dam densities in sc_sucker
ggplot(data = sc_sucker, aes(x = nabd_denscat)) +
  geom_histogram() +
  ggtitle("Dam densities - catchment scale")
#> NOTE: Only two sites have non-zero densities at the catchment scale! This
#> means we should probably not use this at all...

# View distribution of watershed dam densities in sc_sucker
ggplot(data = sc_sucker, aes(x = nabd_densws)) +
  geom_histogram() +
  ggtitle("Dam densities - watershed scale")
#> NOTE: This looks much better! Still a lot of zeros, but much more contrast.
#> Should re-run code to get StreamCat data so it only includes watershed data

# Same as above, but with log(n + 1) transformation
ggplot(data = sc_sucker, aes(x = log(nabd_densws + 1))) +
  geom_histogram() +
  ggtitle("Dam densities (log +1) - watershed scale")
#> NOTE: This barely helps with skew! Should discourage tranformations...

# Make density plot comparing nabd_densws in sc_sucker vs sc_range
ggplot() +
  geom_density(data = sc_range, aes(x = nabd_densws), fill = "grey50") +
  geom_density(data = sc_sucker, aes(x = nabd_densws),
               fill = "red", alpha = 0.5) +
  ggtitle("Longnose sucker - raw dam density (occupied vs all sites)")
#> NOTE: Does seem like they prefer areas with fewer dams, but hard to tell

# Make density plot comparing log(nabd_densws + 1) in sc_sucker vs sc_range
ggplot() +
  geom_density(data = sc_range, aes(x = log(nabd_densws + 1)), fill = "grey50") +
  geom_density(data = sc_sucker, aes(x = log(nabd_densws + 1)),
               fill = "red", alpha = 0.5) +
  ggtitle("Longnose sucker - raw dam density (occupied vs all sites)")
#> NOTE: Same pattern, log-transform doesn't help...



# Explore relationships -----

# Join sc_sucker with suckerdata and add dam count
suckerdata_final <- suckerdata |>
  left_join(sc_sucker |>
              select(COMID, nabd_densws, wsareasqkm), by = join_by(COMID)) |>
  mutate(nabd_dams = round(nabd_densws * wsareasqkm, 0)) |>
  slice_head(n = 1, by = SiteNumber)


## Dam data ##
# View distribution of watershed dam density in suckerdata_final
ggplot(data = suckerdata_final, aes(x = nabd_densws)) +
  geom_histogram() +
  ggtitle("Dam densities - watershed scale")
#> NOTE: Looks the same as above!

# View distribution of watershed log(dam density + 1) in suckerdata_final
ggplot(data = suckerdata_final, aes(x = log(nabd_densws + 1))) +
  geom_histogram() +
  ggtitle("Dam densities - watershed scale")
#> NOTE: Looks the same as above!

# View distribution of watershed dam counts in suckerdata_final
ggplot(data = suckerdata_final, aes(x = nabd_dams)) +
  geom_histogram() +
  ggtitle("Dam count - watershed scale")
#> NOTE: Looks much more skewed!

# View distribution of watershed log(dam count + 1) in suckerdata_final
ggplot(data = suckerdata_final, aes(x = log(nabd_dams + 1))) +
  geom_histogram() +
  ggtitle("Dam count - watershed scale")
#> NOTE: Looks better, but still more skewed than dam densities


## Count vs density relationships ###
# Plot raw sucker counts against nabd_densws
ggplot(data = suckerdata_final, aes(x = nabd_densws, y = Count)) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts vs dam density")

# Plot log sucker counts against nabd_densws
ggplot(data = suckerdata_final, aes(x = nabd_densws, y = log(Count))) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts (log) vs dam density")

# Plot sucker counts against nabd_densws on log-log scale
ggplot(data = suckerdata_final, aes(x = log(nabd_densws + 1), y = log(Count))) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts (log) vs dam density (log)")
#> NOTE: All relationships are super noisy! There is a big outlier for dam
#> density that might change things, which I test below


## Count vs density relationships no outlier ###
# Plot log sucker counts against nabd_densws with no outlier
ggplot(data = suckerdata_final |> filter(nabd_densws < 0.05), 
       aes(x = nabd_densws, y = log(Count))) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts (log) vs dam density")
#> NOTE: Relationship is still very weak, and if anything is slightly positive!


## Count vs dams relationships no outlier ###
# Plot log sucker counts against nabd_dams
ggplot(data = suckerdata_final, aes(x = nabd_dams, y = log(Count))) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts (log) vs dam count")
#> NOTE: Extremely noisey, but relationship is driven by large values, so should
#> try log-transforming dam counts below

# Plot sucker counts against nabd_dams on log-log scale
ggplot(data = suckerdata_final, aes(x = log(nabd_dams + 1), y = log(Count))) +
  geom_point(size = 3, alpha = 0.5) +
  geom_smooth(method = lm) +
  ggtitle("Sucker counts (log) vs dam count (log)")
#> NOTE: Still extremely noisey with a slight positive effect. Should give
#> students both variables in raw and log-transformed format!



# Finalize StreamCat data -----

# View sc_sucker
head(sc_sucker)

# Make final project dataset by renaming, mutating, and selecting columns
final_project <- sc_sucker |>
  rename(DamDensity_ws = nabd_densws) |>
  mutate(
    log_DamDensity = log(DamDensity_ws + 1),
    DamCount_ws = round(DamDensity_ws * wsareasqkm, 0),
    log_DamCount = log(DamCount_ws + 1)
  ) |>
  select(COMID, DamDensity_ws, log_DamDensity, DamCount_ws, log_DamCount) |>
  as_tibble()

# Check for NAs in final_project
rowSums(is.na(final_project))
final_project |> filter(if_any(everything(), is.na))
#> NOTE: Looks like no NAs at all! Should be good to save this!

# Save final_project as an RDS file
write_rds(final_project, here("data", "dam-data.RDS"))

# Re-read dam data to check it
read_rds(here("data", "dam-data.RDS"))

