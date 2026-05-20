#> By: Brian Gallagher
#> Date: March 5, 2026
#> Folder: C:\Users\gallagherb\Desktop\Teaching\BIOL_374B\data
#> Project: BIOL_374B.prj
#> Script: 01-full-dataset-creation.R

#> The purpose of this script is to create our full dataset for BIOL-374-B.
#> It will contain fish sampling data from EPA and USGS, elevation data from
#> elevatr/USGS, select habitat data from EPA, native range data from USGS, 
#> taxonomic data from fishbase, HUCs and COMIDs from USGS, and other spatial 
#> information if needed.



# Setup -----

# Load packages
library(tidyverse)
library(janitor)
library(here)
library(finsyncR)
library(sf)
library(tigris)
library(nhdplusTools)
library(rfishbase)
library(elevatr)

# Use here package to confirm relative file paths
here::i_am("data/01-full-dataset-creation.R")
#> NOTE: here() starts at C:/Users/gallagherb/Desktop/Teaching/BIOL_374B

# Set the black and white theme as default in ggplot2
theme_set(theme_bw())



# Get site information and fish data from finsyncR -----

# Get site information
sites <- getFishData(dataType = "abun", taxonLevel = "Species", 
                     agency = c("USGS", "EPA"), hybrid = FALSE, 
                     sharedTaxa = TRUE, boatableStreams = TRUE) |>
  filter(SampleMethod == "Shocking", !is.na(FishCollection),
         Longitude_dd > -130) |>
  select(Agency:MethodEffort_units) |>
  slice_head(by = SiteNumber, n = 1)
#> NOTE: 4,757 obs of 23 variables

# Verify all sites look like they're in CONUS
ggplot(data = sites) + 
  geom_point(aes(x = Longitude_dd, y = Latitude_dd))
#> NOTE: Looks good for now! Will finalize things using sf later...

# Get fish data with repeated measures by species and year
fishdat <- getFishData(dataType = "abun", taxonLevel = "Species", 
                      agency = c("USGS", "EPA"), hybrid = FALSE, 
                      sharedTaxa = TRUE, boatableStreams = TRUE) |>
  filter(SampleMethod == "Shocking", !is.na(FishCollection),
         Longitude_dd > -130) |>
  pivot_longer(
    cols = 24:445,
    names_to = "Species_NRSA", values_to = "Count"
  ) |>
  select(-c(ProjectLabel, StudyReachName, FishCollection)) |>
  filter(Count > 0)

# View fishdat properties as a tibble
tibble(fishdat)
#> NOTE: Total of 91,3014 obs of 22 variables. This is MASSIVE! We can 
#> reduce the size of it by only retaining fish species that are in USGS
#> NAS. We can also add game/nongame designations by Donaldson et al (2011).



# NAS native designations -----

# Paste location of HUC8 data file to join with sites
path2huc <- ("C:/Users/gallagherb/Desktop/Postdoc at Whitman/Teaching/R Projects/01-range-map-examples/HUC8_data.rds")

# Check CRS of HUC8 file
head(read_rds(path2huc))
#> NOTE: Projected CRS is NAD83/CONUS Albers, which is correct

# Create sf version of sites with HUC8 information added
sites_huc <- sites |>
  st_as_sf(coords = c("Longitude_dd", "Latitude_dd"), 
           crs = 4326, remove = FALSE) |>
  st_transform(crs = 5070) |>
  st_join(read_rds(path2huc) |> select(huc8), join = st_intersects) |>
  rename(HUC8 = huc8) |>
  select(SiteNumber, HUC8) |>
  mutate(
    HUC2 = str_sub(HUC8, start = 1, end = 2),
    HUC4 = str_sub(HUC8, start = 1, end = 4),
    HUC6 = str_sub(HUC8, start = 1, end = 6)
  ) |>
  relocate(SiteNumber, HUC2, HUC4, HUC6, HUC8)
#> NOTE: 4,757 obs of 6 variables, as expected

# Import NAS data
nasdat <- read_rds(here("data", "USGS_NAS", "NAS_range_data.rds")) |>
  filter(subspecies == "No") |>
  rename(
    HUC8 = huc8,
    Status = native
    ) |>
  mutate(Species_NRSA = str_replace(sp, pattern = " ", replacement = ".")) |>
  select(Species_NRSA, HUC8, Status)
#> NOTE: 67,698 obs of species, HUC8, and native/nonnative status



# Game species designations -----

# Import game species designations from Donaldson et al (2011)
gamedat <- read_csv(here("data", "Donaldson2011_GameFish", "Species list.csv")) |>
  select(Species_NRSA, Type)
#> NOTE: 325 species are labeled as game fish, which they define using data
#> from the International Game Fish Association (IGFA). Any species that is
#> not in this list can be labeled as "Non-Game" in the final dataset



# USGS site elevation data -----

# Test out get_elev_point() function from elevatr
get_elev_point(sites_huc |> 
                 filter(SiteNumber == "USGS-01477120"), src = "epqs")
#> NOTES: It worked! Output pasted below.
#> Simple feature collection with 1 feature and 7 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 1747538 ymin: 2049365 xmax: 1747538 ymax: 2049365
#> Projected CRS: NAD83 / Conus Albers
#> SiteNumber    HUC2 HUC4   HUC6     HUC8                geometry elevation elev_units
#> USGS-01477120   02 0204 020402 02040202 POINT (1747538 2049365)      3.25     meters

# Obtain elevations at all sites using elevatr package
#sites_elev <- get_elev_point(sites_huc |>
                               #select(SiteNumber), src = "epqs") |>
  #rename(Elevation_m = elevation) |>
  #select(-elev_units)
#> NOTE: Takes 58 minutes to run because there are 4757 sites!
#> Started at 9:23, ended at 10:21. Save it below to avoid future runs!

# View sites_elev
#sites_elev
#> NOTE: Returns a sf object with SiteNumber, Elevation_m and geometry

# Save sites_elev as an RDS file into the data folder
#saveRDS(sites_elev, here("data", "USGS_Elevation", "usgs-elevations.RDS"))

# Re-import sites_elev if needed
sites_elev <- read_rds(here("data", "USGS_Elevation", "usgs-elevations.RDS"))

# Plot sites and color by elevation as a check
ggplot() + 
  geom_sf(data = sites_elev, 
          aes(color = Elevation_m), size = 1, alpha = 0.8) +
  scale_color_gradient2(
    low = "darkgreen", 
    mid = "gold", 
    high = "grey90", 
    midpoint = 1500
  )
#> NOTE: Looks good! There are some NAs in the west USA, but not too many



# EPA site habitat data -----

# Import key habitat data from EPA NRSA
habdat <- read_rds(here("data", "EPA_NRSA", "NRSA_keyhabitat_data.RDS")) |>
  mutate(
    UID = as.character(UID),
    SUB_DMM = 10^LSUB_DMM,
    XSLOPE = XSLOPE + 0.00001
         ) |>
  select(UID, XSLOPE, SUB_DMM, XCMGW) |>
  rename(
    Slope_pct = XSLOPE,
    Diameter_mm = SUB_DMM,
    WoodyCover = XCMGW
  )
habdat
#> NOTE: UID is the equivalent of SampleID for EPA sites in fishdat. Changed
#> variable names so they are easier to understand. Check measures of wetted
#> width below, which are already in fishdat and sites datasets

# Count number of NAs in both width measures in sites
sites |>
  summarize(across(c(WettedWidth, PredictedWettedWidth_m), ~sum(is.na(.))))
#> NOTE: 1156 NAs in WettedWidth, but only 713 in PredictedWettedWidth_m.
#> Probably best to use the latter to fill in NAs for the former, since it 
#> also predicts width values for some (but not all) USGS sites. Compare these
#> two measures of width below

# Compare both width measures in sites
ggplot(data = sites, aes(x = WettedWidth, y = PredictedWettedWidth_m)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_x_log10(guide = "axis_logticks") +
  scale_y_log10(guide = "axis_logticks")
#> NOTE: Looks pretty good! Not perfect prediction and would not use it in
#> a publication, but can try to fill in as many NAs as possible with 
#> predictions for the purposes of the class.



# FishBase taxonomic data -----

# Import fish taxonomic details from FishBase
fbdat <- read_rds(here("data", "FishBase", "FishBase_data.RDS")) |>
  mutate(Species_NRSA = str_replace(Species_FishBase, 
                                    pattern = " ", replacement = ".")) |>
  select(Species_NRSA, Genus, Family, Order, FBname) |>
  rename(CommonName = FBname)
#> NOTE: 657 obs of 5 variables, only containing key taxonomic info for
#> species observed in government surveys. Should cover all species with
#> NAS data in final dataset, but we will see below...

# Remove duplicates while accounting for NAs across all columns
fbdat <- fbdat |>
  group_by(Species_NRSA) |>
  mutate(na_count = rowSums(is.na(across(everything())))) |>
  slice_min(na_count, with_ties = FALSE) |>
  select(-na_count)
#> NOTE: 624 obs of 5 variables, so some duplicates have been removed and 
#> most species look complete! Exception is 10 species with no common name



# Import and save spatial data -----

# Import state map from tigris package as sf object
states <- tigris::states(cb = TRUE, progress_bar = FALSE) |>
  filter(!STUSPS %in% c('HI', 'PR', 'AK', 'MP', 'GU', 'AS', 'VI')) |>
  st_transform(crs = 5070)
#> NOTE: Projected in CONUS Albers (crs = 5070). 49 obs of 10 variables, which
#> we will select from before saving

# Define bounding box in WGS84 (crs = 4326)
bbox_4326 <- st_bbox(st_transform(states, 4326))
#> NOTE: The nhdplusTools web services typically require data in WGS84 
#> (EPSG: 4326). While the package attempts to handle transformations for 
#> you, passing an AOI in a projected CRS (like 5070) can sometimes cause 
#> "bounding box drift" where the query area doesn't line up perfectly with 
#> the server's data.

# Import HUC2 map from nhdplusTools package from the bounding box
huc2 <- get_huc(AOI = st_as_sfc(bbox_4326), type = "huc02") |>
  relocate(huc2, name) |>
  rename(HUC2 = huc2) |>
  st_transform(crs = 5070) |>
  st_intersection(st_combine(states)) |>
  st_simplify(dTolerance = 1000, preserveTopology = TRUE)
#> NOTE: Projected in CONUS Albers (crs = 5070). 18 obs of 14 variables, which
#> we will select from before saving. Also lowered the resolution to 1km to 
#> make the final object smaller

# Map 2-digit HUCs over US basemap
ggplot() +
  geom_sf(data = states, linetype = "dotted", fill = "white") +
  geom_sf(data = huc2, fill = "orange", alpha = 0.5) +
  labs(title = "USGS 2-digit hydrologic units (HUC2)",
       subtitle = "Simplified to 1km and clipped to lower 48 states")
#> NOTE: Looks good!

# Save US basemap with key features
states |>
  select(STUSPS, NAME) |>
  rename(STATE = STUSPS) |>
  st_simplify(dTolerance = 1000, preserveTopology = TRUE) |>
  saveRDS(here("data", "sf-states.RDS"))
#> NOTE: Also lowered resolution to 1km to make final object smaller

# Save HUC2 with key features
huc2 |>
  select(HUC2, name, areasqkm, states) |>
  saveRDS(here("data", "sf-huc2.RDS"))

# Make another map using lower res data
ggplot() +
  geom_sf(data = read_rds(here("data", "sf-states.RDS")), 
          linetype = "dotted", fill = "white") +
  geom_sf(data = read_rds(here("data", "sf-huc2.RDS")), 
          fill = "orange", alpha = 0.5) +
  labs(title = "USGS 2-digit hydrologic units (HUC2)",
       subtitle = "State and HUC2 boundaries simplified to 1km")
#> NOTE: Still looks good! Can somewhat notice lower resolution, but not major



# Combine everything into final dataset -----

# Check levels of Status in nasdat
summary(as.factor(nasdat$Status))
#> NOTE: Includes both native and Native, which should be combined! Fix this
#> using mutate() below.

# Join sites_huc and nasdat with fishdat
fishdat_final <- fishdat |>
  left_join(st_drop_geometry(sites_huc), by = join_by(SiteNumber)) |>
  left_join(nasdat, by = join_by(Species_NRSA, HUC8)) |>
  mutate(Status = if_else(Status == "native", "Native", Status))
#> NOTE: 91,304 obs of 27 variables as expected. Now has information on
#> HUCs and native/nonnative status

# Check Status levels in fishdat_final
summary(as.factor(fishdat_final$Status))
#> NOTE: Looks good! It is only Introduced, Native, or NA

# Drop data where Status is unknown for that species/HUC8
fishdat_final <- fishdat_final |>
  filter(!is.na(Status))
#> NOTE: 55,640 obs of 27 variables, which is still huge!

# Count number of unique species in fishdat
fishdat_final |>
  count(Species_NRSA)
#> NOTE: 184 species total, so there are lots species that were filtered out
#> because they are not in NAS. These are likely species that are rare, not
#> commonly seen outside their native range, or some combination of both

# Join game or nongame status for each species based on gamedat
fishdat_final <- fishdat_final |>
  left_join(gamedat |> unique(), by = join_by(Species_NRSA)) |>
  mutate(Type = if_else(is.na(Type), "Non-Game", "Game"))
#> NOTE: 55,640 obs of 28 variables, as expected

# Check Type levels in fishdat_final
summary(as.factor(fishdat_final$Type))
#> NOTE: Looks good! It is only Game or Non-Game

# Add US state identifiers from states
fishdat_final <- fishdat_final |>
  left_join(sites_huc |>
              select(SiteNumber) |>
              st_join(states |> select(STUSPS), join = st_intersects) |>
              rename(State = STUSPS) |>
              st_drop_geometry(),
            by = join_by(SiteNumber))
#> NOTE: 55,640 obs of 29 variables, as expected

# Check State levels in fishdat_final
summary(as.factor(fishdat_final$State))
#> NOTE: Looks good! No NAs despite using simplified state boundaries

# Add elevation and habitat data
fishdat_final <- fishdat_final |>
  left_join(st_drop_geometry(sites_elev), by = join_by(SiteNumber)) |>
  left_join(habdat, by = join_by("SampleID" == "UID"))
#> NOTE: 55,640 obs of 33 variables, as expected

# Create new composite wetted width variable called Width_m
fishdat_final <- fishdat_final |>
  mutate(Width_m = if_else(is.na(WettedWidth) | WettedWidth < 0.1, 
         PredictedWettedWidth_m, WettedWidth))
#> NOTE: 55,640 obs of 34 variables, as expected

# Join detailed taxonomy for each species based on fbdat
fishdat_final <- fishdat_final |>
  left_join(fbdat, by = join_by(Species_NRSA))
#> NOTE: 55,640 obs of 38 variables, as expected



# Clean and reorder final dataset -----

# Check that fishdat_final is a tibble
fishdat_final
#> NOTE: It is! This should make it easier to work with below...

# View fishdat_final
glimpse(fishdat_final)
#> NOTES: Okay! Now we just need to remove variables we don't need, rename
#> some variables, and re-order them so they are displayed in a way that
#> accounts for their resolution and basic type

# First, remove unnecessary variables step-by-step with justifications
fishdat_final <- fishdat_final |>
  # Remove year, month, and day of year - these can be retrieved from date
  select(-c(CollectionYear, CollectionMonth, CollectionDayOfYear)) |>
  # Remove coord datum, ecoregion and width - these are redundant or not needed
  select(-c(CoordinateDatum, NARS_Ecoregion, WettedWidth, 
            PredictedWettedWidth_m)) |>
  # Remove sample method and effort units - these are not needed
  select(-c(SampleMethod, MethodEffort_units))
fishdat_final
#> NOTE: 55,640 observations of 29 variables, as expected!

# Next, rename some variables step-by-step with justifications
fishdat_final <- fishdat_final |>
  # Reformat and rename Species_NRSA - simplified with <Genus species> name
  mutate(Species_NRSA = str_replace(Species_NRSA, "\\.", " ")) |>
  rename(Species = Species_NRSA) |>
  # Rename ReachLengthFished_m and MethodEffort - simpler and with units
  rename(Effort_min = MethodEffort) |>
  rename(LengthFished_m = ReachLengthFished_m)
fishdat_final
#> NOTE: Still same size, but with shorter variable names!

# Lastly, reorder columns so that we show information in sensible order
fishdat_final <- fishdat_final |>
  # Relocate Agency after SampleID
  relocate(Agency, .after = SampleID) |>
  # Relocate CommonName, Count, and taxa info after CollectionDate
  relocate(CommonName, Count, Species, Genus:Order, .after = CollectionDate) |>
  # Relocate Status and Type species info after Order
  relocate(Status, Type, .after = Order) |>
  # Relocate sampling information after Type
  relocate(LengthFished_m, Effort_min, SampleTypeCode, .after = Type) |>
  # Relocate location information after Lat/Lon
  relocate(State, HUC2:HUC8, COMID, .after = Longitude_dd) |>
  # Relocate Width_m so it is listed first among habitat variables
  relocate(Width_m, .after = Elevation_m)
fishdat_final
#> NOTE: Still same size, but variables in order now! Organized as sample IDs,
#> species data (counts, taxonomy, type), sampling details, location attributes
#> (lat/lon, state, hydrologic IDs), basic attributes (elevation, order), and 
#> specific habitat data.



# Summarize and map final dataset -----

# Determine number of unique EPA and USGS samples
fishdat_final |>
  count(Agency, SampleID) |>
  count(Agency)
#> NOTE: 5048 EPA samples and 2404 USGS samples

# Determine number of unique EPA and USGS sites
fishdat_final |>
  count(Agency, SiteNumber) |>
  count(Agency)
#> NOTE: 3411 EPA sites and 1096 USGS sites. 4507 sites overall, which is
#> ~95% of the sites we started out with (n = 4757). Also suggests that
#> USGS sites tend to have more samples over time, which matches expectations

# Determine number of years sampled at all sites
fishdat_final |>
  mutate(Year = year(CollectionDate)) |>
  count(SiteNumber, Year) |>
  count(SiteNumber, name = "n_years") |>
  count(n_years, name = "n_sites")
#> NOTE: Vast majority of sites are only sampled once (n = 3278) and only
#> 38 sites are sampled for 10 years or more. Will look at locations of these
#> "time-series sites" below

# Calculate richness at sites
fishdat_final |>
  group_by(SampleID) |>
  summarize(Richness = n()) |>
  arrange(desc(Richness))
#> NOTE: Richness values top out at 28, which is quite a bit lower than my
#> GEB analysis. I assume this is because we filtered out many species that
#> did not have NAS range data

# Map species richness across samples using GEB color scheme
fishdat_final |>
  slice_head(by = SampleID, n = 1) |>
  left_join(fishdat_final |> 
              group_by(SampleID) |> 
              summarize(Richness = n())) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, color = Richness)) +
  scale_color_gradient2(
    low = "steelblue", 
    mid = "yellow", 
    high = "red", 
    midpoint = 14
  )
#> NOTE: Looks great! Diversity is clearly still higher in the southeast
#> and in the Mississippi Basin, even though a bunch of species are missing.

# Map unique sites and color by State
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, color = State)) +
  scale_color_viridis_d()
#> NOTE: Looks good! 49 states including DC, as expected

# Map unique sites and color by HUC2
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, color = HUC2)) +
  scale_color_viridis_d()
#> NOTE: Looks good! 18 HUC2s, as expected

# Map unique sites and color by StreamOrder
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, color = StreamOrder)) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! High order streams track locations of large rivers

# Map unique sites and color by Elevation_m
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, color = Elevation_m)) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! Can see Rockies, Appalachians, and other mountains

# Map unique sites and color by Width_m with log10 transformation
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, 
                 color = log10(Width_m))) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! Tracks location of large rivers, similar to order

# Map unique sites and color by Slope_pct with log10 transformation
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, 
                 color = log10(Slope_pct))) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! Lots of NAs, but higher slope values in mountainous areas
#> and lower ones in river valleys and Coastal Plain

# Map unique sites and color by Diameter_mm with log10 transformation
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, 
                 color = log10(Diameter_mm))) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! Coarser substrates in mountains and more silt in river
#> valleys and coasts

# Map unique sites and color by WoodyCover
fishdat_final |>
  slice_head(by = SiteNumber, n = 1) |>
  ggplot() +
  geom_point(aes(x = Longitude_dd, y = Latitude_dd, 
                 color = WoodyCover)) +
  scale_color_viridis_c(option = "turbo")
#> NOTE: Looks good! Not a ton of contrast, but high woody cover in the west,
#> southeast, and New England, and low in the Great Plains and southwest.
#> Everything is good to go!



# Save final dataset -----

# Save final dataset with all variables
fishdat_final |>
  saveRDS(here("data", "fish-data.RDS"))





# Failed: NAS SEINeD data -----

# Export first csv file with info needed for USGS NAS SEINeD tool
fishdat |>
  select(Species_NRSA, Latitude_dd, Longitude_dd, CollectionDate, SampleID) |>
  mutate(Species_NRSA = str_replace(Species_NRSA, "\\.", " ")) |>
  rename(
    `Scientific Name` = Species_NRSA,
    Latitude = Latitude_dd,
    Longitude = Longitude_dd,
    Date = CollectionDate
  ) |>
  slice(1:49999) |>
  write_csv(file = here("data", "NAS_input1.csv"))
#> NOTE: Need data on Scientific Name, Latitude, Longitude, Date, and
#> also include SampleID. Need to upload two separate files.
#> Link: https://nas.er.usgs.gov/seined/

# Export second csv file with info needed for USGS NAS SEINeD tool
fishdat |>
  select(Species_NRSA, Latitude_dd, Longitude_dd, CollectionDate, SampleID) |>
  mutate(Species_NRSA = str_replace(Species_NRSA, "\\.", " ")) |>
  rename(
    `Scientific Name` = Species_NRSA,
    Latitude = Latitude_dd,
    Longitude = Longitude_dd,
    Date = CollectionDate
  ) |>
  slice(50000:91304) |>
  write_csv(file = here("data", "NAS_input2.csv"))


#> NOTE: Tried putting both of these files through the SEINeD tool, but it
#> DID NOT WORK! Kept timing out, presumably because the files are too large.
#> Used another approach to incorporate NAS data, by joining data from sites 
#> with USGS HUC8 data in sf format.

