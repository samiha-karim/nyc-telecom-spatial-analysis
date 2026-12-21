# Install required packages (uncomment to install).
# install.packages(c("spatstat", "sf", "dplyr", "ggplot2", "tmap", "tidyr", "spdep", "e1071"))

# Load required libraries.
library(spatstat)
library(sf)
library(dplyr)
library(ggplot2)
library(tmap)
library(tidyr)
library(spdep)
library(e1071)

# Read telecommunication pole reservation locations data. 
telecom_poles_df <- read.csv("Mobile_Telecommunications_Franchise_Pole_Reservation_Locations_20261029.csv")

# Look at dimensions and column names of telecom poles dataset. 
dim(telecom_poles_df)
names(telecom_poles_df)

# Create table showing counts and percentages of each status. 
table(telecom_poles_df$Status, useNA = "ifany")
status_summary <- telecom_poles_df %>%
  count(Status, name = "pole_count") %>%
  mutate(
    percentage = round(pole_count / sum(pole_count) * 100, 2)
  )

status_summary

# Filter datasets to extract separate datasets by status and convert to sf spatial objects with EPSG:4326.
telecom_poles_df_i <- telecom_poles_df %>% filter(Status=="Installed")
telecom_poles_df_p <- telecom_poles_df %>% filter(Status=="Proposed")
telecom_poles_df_a <- telecom_poles_df %>% filter(Status=="Approved")
tp_sf <- st_as_sf(telecom_poles_df, coords = c("Longitude", "Latitude"), crs = 4326) 
tpi_sf <- st_as_sf(telecom_poles_df_i, coords = c("Longitude", "Latitude"), crs = 4326) 
tpp_sf <- st_as_sf(telecom_poles_df_p, coords = c("Longitude", "Latitude"), crs = 4326) 
tpa_sf <- st_as_sf(telecom_poles_df_a, coords = c("Longitude", "Latitude"), crs = 4326) 

# Create projected spatial objects with local CRS, EPSG:2263.
tp_projected <- st_transform(tp_sf, crs = 2263)
tpi_projected <- st_transform(tpi_sf, crs = 2263)
tpp_projected <- st_transform(tpp_sf, crs = 2263)
tpa_projected <- st_transform(tpa_sf, crs = 2263)

# Plot color-coded map of pole reservation location coordinates by status. 
ggplot() +
  geom_sf(
    data = tp_projected,
    aes(color = Status),
    size = 0.5,
    alpha = 0.7
  ) +
  scale_color_manual(values = c(
    "Proposed" = "orange",
    "Approved" = "blue",
    "Installed" = "darkgreen"
  )) +
  labs(
    title = "NYC Telecommunications Pole Locations by Status",
    color = "Development Status"
  ) +
  theme_minimal()

# Define study boundary polygon for point-pattern analysis and convert back into spatstat 'ppp'.
study_bbox_tp <- st_as_sfc(st_bbox(c(xmin = -74.26, xmax = -73.68, ymin = 40.49,  ymax = 40.92), crs = 4326))

# Project to local CRS, EPSG:2263, and convert to observation window. 
study_bbox_projected <- st_transform(study_bbox_tp, crs = 2263)
study_owin_tp <- as.owin(st_geometry(study_bbox_projected))

# Convert to planar point pattern objects.
tp_ppp <- as.ppp(st_coordinates(tp_projected), W = study_owin_tp)
tpi_ppp <- as.ppp(st_coordinates(tpi_projected), W = study_owin_tp)
tpa_ppp <- as.ppp(st_coordinates(tpa_projected), W = study_owin_tp)
tpp_ppp <- as.ppp(st_coordinates(tpp_projected), W = study_owin_tp)

# Run quadrat tests of each status's ppp.
quadrat.test(tpi_ppp, nx=5, ny=5)
quadrat.test(tpa_ppp, nx=5, ny=5)
quadrat.test(tpp_ppp, nx=5, ny=5)

# Calculate KDE surfaces for each status. 
kde_proposed <- density(tpp_ppp, sigma = 2000)
kde_approved <- density(tpa_ppp, sigma = 2000)
kde_installed <- density(tpi_ppp, sigma = 2000)

# Create a shared color scale across all three maps using a common maximum.
common_max <- max(
  kde_proposed$v,
  kde_approved$v,
  kde_installed$v
)

# Set plotting device for KDE maps.
par(
  mfrow = c(1, 3),
  mar = c(2, 2, 3, 4),
  oma = c(0, 0, 1, 0)
)

# Plot KDE maps to look at pole reservation location concentrations.

# Proposed
plot(
  kde_proposed,
  main = "Proposed Locations",
  zlim = c(0, common_max),
  col = hcl.colors(100, "YlOrRd", rev = TRUE)
)
contour(
  kde_proposed,
  add = TRUE,
  nlevels = 5,
  drawlabels = FALSE,
  lwd = 0.6
)

# Approved
plot(
  kde_approved,
  main = "Approved Locations",
  zlim = c(0, common_max),
  col = hcl.colors(100, "YlOrRd", rev = TRUE)
)
contour(
  kde_approved,
  add = TRUE,
  nlevels = 5,
  drawlabels = FALSE,
  lwd = 0.6
)

# Installed
plot(
  kde_installed,
  main = "Installed Locations",
  zlim = c(0, common_max),
  col = hcl.colors(100, "YlOrRd", rev = TRUE)
)
contour(
  kde_installed,
  add = TRUE,
  nlevels = 5,
  drawlabels = FALSE,
  lwd = 0.6
)

# Reset plotting layout.
par(mfrow = c(1, 1))

# Read census tract boundaries.
tracts <- st_read("/Users/samikarim/Downloads/nyct2020_26c/nyct2020.shp")

# Transform census tract boundaries to local CRS, EPSG:2263.
tracts <- st_transform(tracts, 2263)

# Join the projected pole reservation location point coordinates to the tracts' GEOID using st_within.
poles_tracts <- st_join(tp_projected, tracts["GEOID"],join=st_within)

# Calculate the count of poles per census tract while retaining GEOID and status.
tracts_count <- poles_tracts %>% st_drop_geometry() %>% count(GEOID,Status)

# Convert data from long format to wide format, creating separate columns for each status
tracts_counts_wide <- tracts_count %>% pivot_wider(names_from=Status,values_from=n,values_fill=0)

# Join pole reservation counts to census tracts and replace NA values with 0.
tracts_aggregated <- tracts %>%
  left_join(tracts_counts_wide, by = "GEOID") %>%
  mutate(
    across(
      c(Proposed, Approved, Installed),
      ~ replace_na(.x, 0)
    )
  )

# Add columns of census tract area by square miles and pole densities across all statuses.
tracts_aggregated <- tracts_aggregated %>% 
  mutate(
    area_sqmi=as.numeric(st_area(geometry))/27878400,
    proposed_density= Proposed/area_sqmi,
    approved_density=Approved/area_sqmi,
    installed_density=Installed/area_sqmi
  )

# Write an aggregated tracts spatial object file as a geopackage. 
st_write(tracts_aggregated,"nyc_telecom_status_tracts_agg.gpkg",delete_dsn=TRUE)

# Look at the interim aggregated dataset. 
glimpse(tracts_aggregated)

# Create a choropleth map for each status' density by census tract.

# Proposed
tm_shape(tracts_aggregated) +
  tm_polygons("proposed_density",
              style = "jenks",
              n = 5,
              palette = "Reds",
              title = "Poles per sq. mile") +
  tm_layout(
    main.title = "Proposed Pole Density by Census Tract",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

# Approved
tm_shape(tracts_aggregated) +
  tm_polygons("approved_density",
              style = "jenks",
              n = 5,
              palette = "Blues",
              title = "Poles per sq. mile") +
  tm_layout(
    main.title = "Approved Pole Density by Census Tract",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

# Installed
tm_shape(tracts_aggregated) +
  tm_polygons("installed_density",
              style = "jenks",
              n = 5,
              palette = "Greens",
              title = "Poles per sq. mile") +
  tm_layout(
    main.title = "Installed Pole Density by Census Tract",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

# Create a spatial neighbors list using queen's contiguity. 
ta_q <- poly2nb(tracts_aggregated, queen = TRUE)
summary(ta_q)

# Create a row-standardized spatial weights list that allows zero-neighbor islands.
t_lw_q <- nb2listw(ta_q, style = "W", zero.policy = TRUE)

# Conduct a Global Moran's I test to examine spatial autocorrelation with 999 permutations.
set.seed(123)

# Proposed
moran_test_p <- moran.mc(tracts_aggregated$proposed_density, listw = t_lw_q, nsim = 999, zero.policy
                         = TRUE)

# Approved
moran_test_a <- moran.mc(tracts_aggregated$approved_density, listw = t_lw_q, nsim = 999, zero.policy
                         = TRUE)

# Installed
moran_test_i <- moran.mc(tracts_aggregated$installed_density, listw = t_lw_q, nsim = 999, zero.policy
                         = TRUE)

moran_test_p
moran_test_a
moran_test_i

# Conduct a Local Moran's I test to identify local spatial clustering.

# Proposed
local_m_p <- localmoran(
  tracts_aggregated$proposed_density,
  listw = t_lw_q,
  zero.policy = TRUE
)

# Approved
local_m_a <- localmoran(
  tracts_aggregated$approved_density,
  listw = t_lw_q,
  zero.policy = TRUE
)

# Installed
local_m_i <- localmoran(
  tracts_aggregated$installed_density,
  listw = t_lw_q,
  zero.policy = TRUE
)

# Examine Local Moran's I tests.
head(local_m_p)
head(local_m_a)
head(local_m_i)

# Designate a p-value cutoff.
p_cutoff <- 0.05

# Apply FDR correction to Local Moran's I p-values.
# Classify census tracts into LISA cluster categories using significance threshold.

# Proposed
local_m_p_p_adj <- p.adjust(local_m_p[, 5], method = "fdr")
quadrant_p <- attr(local_m_p, "quadr")[, "pysal"]

tracts_aggregated$lisa_proposed <- "Not Significant"

tracts_aggregated$lisa_proposed[
  quadrant_p == "High-High" & local_m_p_p_adj < p_cutoff
] <- "High-High"

tracts_aggregated$lisa_proposed[
  quadrant_p == "Low-Low" & local_m_p_p_adj < p_cutoff
] <- "Low-Low"

tracts_aggregated$lisa_proposed[
  quadrant_p == "High-Low" & local_m_p_p_adj < p_cutoff
] <- "High-Low"

tracts_aggregated$lisa_proposed[
  quadrant_p == "Low-High" & local_m_p_p_adj < p_cutoff
] <- "Low-High"


# Approved
local_m_a_p_adj <- p.adjust(local_m_a[, 5], method = "fdr")
quadrant_a <- attr(local_m_a, "quadr")[, "pysal"]

tracts_aggregated$lisa_approved <- "Not Significant"

tracts_aggregated$lisa_approved[
  quadrant_a == "High-High" & local_m_a_p_adj < p_cutoff
] <- "High-High"

tracts_aggregated$lisa_approved[
  quadrant_a == "Low-Low" & local_m_a_p_adj < p_cutoff
] <- "Low-Low"

tracts_aggregated$lisa_approved[
  quadrant_a == "High-Low" & local_m_a_p_adj < p_cutoff
] <- "High-Low"

tracts_aggregated$lisa_approved[
  quadrant_a == "Low-High" & local_m_a_p_adj < p_cutoff
] <- "Low-High"


# Installed
local_m_i_p_adj <- p.adjust(local_m_i[, 5], method = "fdr")
quadrant_i <- attr(local_m_i, "quadr")[, "pysal"]

tracts_aggregated$lisa_installed <- "Not Significant"

tracts_aggregated$lisa_installed[
  quadrant_i == "High-High" & local_m_i_p_adj < p_cutoff
] <- "High-High"

tracts_aggregated$lisa_installed[
  quadrant_i == "Low-Low" & local_m_i_p_adj < p_cutoff
] <- "Low-Low"

tracts_aggregated$lisa_installed[
  quadrant_i == "High-Low" & local_m_i_p_adj < p_cutoff
] <- "High-Low"

tracts_aggregated$lisa_installed[
  quadrant_i == "Low-High" & local_m_i_p_adj < p_cutoff
] <- "Low-High"

# Look at the tables for the LISA tract categories.
table(tracts_aggregated$lisa_proposed)
table(tracts_aggregated$lisa_approved)
table(tracts_aggregated$lisa_installed)

# Create the map colors for each LISA category.
map_colors <- c(
  "High-High" = "red",
  "Low-Low" = "blue",
  "High-Low" = "purple4",
  "Low-High" = "mediumpurple1",
  "Not Significant" = "grey90"
)

# Create LISA maps to show local spatial cluster categorization.

# Proposed
map1 <- tm_shape(tracts_aggregated) +
  tm_polygons(
    "lisa_proposed",
    fill.scale = tm_scale_categorical(values = map_colors)
  ) +
  tm_layout(
    main.title = "Proposed Poles: Local Moran's I (Queen Contiguity)",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

# Approved
map2 <- tm_shape(tracts_aggregated) +
  tm_polygons(
    "lisa_approved",
    fill.scale = tm_scale_categorical(values = map_colors)
  ) +
  tm_layout(
    main.title = "Approved Poles: Local Moran's I (Queen Contiguity)",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

# Installed
map3 <- tm_shape(tracts_aggregated) +
  tm_polygons(
    "lisa_installed",
    fill.scale = tm_scale_categorical(values = map_colors)
  ) +
  tm_layout(
    main.title = "Installed Poles: Local Moran's I (Queen Contiguity)",
    main.title.size = 1.1,
    legend.outside = FALSE,
    legend.position = c("left", "top")
  )

map1
map2
map3

# Import ACS race and ethnicity data.
acs_race <- read.csv(
  "~/Downloads/ACSDT5Y2024.B03002_2026-12-17T120535/ACSDT5Y2024.B03002-Data.csv"
)

# Import ACS median household income data.
acs_income <- read.csv(
  "~/Downloads/ACSDT5Y2024.B19013_2026-12-17T120449/ACSDT5Y2024.B19013-Data.csv"
)

# Examine imported datasets.
head(acs_race)
head(acs_income)

# Look at column names of the datasets.
names(acs_race)
names(acs_income)

# Look at dimensions of the datasets.
dim(acs_race)
dim(acs_income)

# Clean race and ethnicity data by changing GEOID, converting various fields into numeric, and creating percentage columns.
acs_race_clean <- acs_race %>%
  filter(GEO_ID != "Geography") %>%
  mutate(
    GEOID = sub("^1400000US", "", GEO_ID),
    total_pop = as.numeric(B03002_001E),
    white_nh = as.numeric(B03002_003E),
    black_nh = as.numeric(B03002_004E),
    asian_nh = as.numeric(B03002_006E),
    hispanic = as.numeric(B03002_012E)
  ) %>%
  mutate(
    pct_white = white_nh / total_pop * 100,
    pct_black = black_nh / total_pop * 100,
    pct_asian = asian_nh / total_pop * 100,
    pct_hispanic = hispanic / total_pop * 100
  ) %>%
  select(
    GEOID, total_pop,
    pct_white, pct_black, pct_asian, pct_hispanic
  )

# Clean income data by by changing GEOID and converting median household income into numeric.
acs_income_clean <- acs_income %>%
  filter(GEO_ID != "Geography") %>%
  mutate(
    GEOID = sub("^1400000US", "", GEO_ID),
    median_income = as.numeric(
      na_if(B19013_001E, "-")
    )
  ) %>%
  select(GEOID, median_income)

# Join income and race/ethnicity data by GEOID.
acs_combined <- acs_race_clean %>%
  left_join(acs_income_clean, by = "GEOID")

# Join the new combined dataset to aggregated tracts dataset by GEOID.
tracts_aggregated <- tracts_aggregated %>%
  left_join(acs_combined, by = "GEOID")

# Add column to aggregated tracts dataset by calculating population density.
tracts_aggregated <- tracts_aggregated %>%
  mutate(pop_density = total_pop / area_sqmi)

# Examine all necessary columns.
summary(tracts_aggregated$median_income)
summary(tracts_aggregated$pct_black)
summary(tracts_aggregated$pct_white)
summary(tracts_aggregated$pct_asian)
summary(tracts_aggregated$pct_hispanic)
summary(tracts_aggregated$pop_density)

# Look at NA columns and sum the total. 
sum(is.na(tracts_aggregated$median_income))

# Create the final data used for regression by filtering out NAs or missing dataset for the following columns. 
regression_data <- tracts_aggregated %>%
  filter(
    !is.na(median_income),
    !is.na(pct_black),
    !is.na(pct_white),
    !is.na(pct_asian),
    !is.na(pct_hispanic),
    !is.na(pop_density)
  )

# Examine entire dataset.
summary(regression_data)

# Examine summary statistics for each variable.
regression_data %>%
  summarise(across(
    c(proposed_density, approved_density, installed_density,
      median_income, pct_black, pop_density),
    list(
      Mean = ~mean(.x, na.rm = TRUE),
      Median = ~median(.x, na.rm = TRUE),
      SD = ~sd(.x, na.rm = TRUE),
      Min = ~min(.x, na.rm = TRUE),
      Max = ~max(.x, na.rm = TRUE)
    )
  ))

# Examine skewness for each variable.
skewness(regression_data$proposed_density, na.rm = TRUE)
skewness(regression_data$approved_density, na.rm = TRUE)
skewness(regression_data$installed_density, na.rm = TRUE)
skewness(regression_data$median_income, na.rm = TRUE)
skewness(regression_data$pct_black, na.rm = TRUE)
skewness(regression_data$pop_density, na.rm = TRUE)

# Fit OLS models predicting density per status using median income, percentage of black residents, and population density.

# Proposed
ols_proposed <- lm(
  proposed_density ~ median_income + pct_black + pop_density,
  data = regression_data
)

# Approved
ols_approved <- lm(
  approved_density ~ median_income + pct_black + pop_density,
  data = regression_data
)

# Installed
ols_installed <- lm(
  installed_density ~ median_income + pct_black + pop_density,
  data = regression_data
)

# Look at regression output.
summary(ols_proposed)
summary(ols_approved)
summary(ols_installed)

# Create a spatial neighbors list using queen's contiguity for census tracts in regression data.
reg_nb_q <- poly2nb(regression_data, queen = TRUE)

# Create a row-standardized spatial weights list that allows zero-neighbor islands.
reg_lw_q <- nb2listw(reg_nb_q, style = "W", zero.policy = TRUE)

# Conduct Global Moran's I test on OLS residuals to check for spatial autocorrelation.

# Proposed
moran.test(
  residuals(ols_proposed),
  reg_lw_q,
  zero.policy = TRUE
)

# Approved
moran.test(
  residuals(ols_approved),
  reg_lw_q,
  zero.policy = TRUE
)

# Installed
moran.test(
  residuals(ols_installed),
  reg_lw_q,
  zero.policy = TRUE
)

# Conduct LM tests to look at spatial dependence in OLS models.

# Proposed
lm_proposed <- lm.RStests(
  ols_proposed, reg_lw_q,
  test = "all", zero.policy = TRUE
)

# Approved
lm_approved <- lm.RStests(
  ols_approved, reg_lw_q,
  test = "all", zero.policy = TRUE
)

# Installed
lm_installed <- lm.RStests(
  ols_installed, reg_lw_q,
  test = "all", zero.policy = TRUE
)

lm_proposed
lm_approved
lm_installed

# Fit spatial error and spatial lag models using the Queen contiguity weights.

# Proposed
sem_proposed <- errorsarlm(
  formula(ols_proposed),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)

# Proposed
slm_proposed <- lagsarlm(
  formula(ols_proposed),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)
 
# Approved
sem_approved <- errorsarlm(
  formula(ols_approved),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)

# Approved
slm_approved <- lagsarlm(
  formula(ols_approved),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)

# Installed
sem_installed <- errorsarlm(
  formula(ols_installed),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)

# Installed
slm_installed <- lagsarlm(
  formula(ols_installed),
  data = regression_data,
  listw = reg_lw_q,
  zero.policy = TRUE
)

# Look at regression output.

# SEM
summary(sem_proposed)
summary(sem_approved)
summary(sem_installed)

# SLM
summary(slm_proposed)
summary(slm_approved)
summary(slm_installed)

# Conduct Global Moran's I test on SLM residuals to check for spatial autocorrelation.

# Proposed
moran.test(
  residuals(slm_proposed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Approved
moran.test(
  residuals(slm_approved),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Installed
moran.test(
  residuals(slm_installed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Conduct Global Moran's I test on SEM residuals to check for spatial autocorrelation.

# Proposed
moran.test(
  residuals(sem_proposed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Approved
moran.test(
  residuals(sem_approved),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Installed
moran.test(
  residuals(sem_installed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Fit spatial durbin models to look at direct and neighboring effects of socioeconomic variables.
set.seed(123)

# Proposed
sdm_proposed <- lagsarlm(
  proposed_density ~ median_income + pct_black + pop_density,
  data = regression_data,
  listw = reg_lw_q,
  Durbin = TRUE,
  zero.policy = TRUE
)

# Approved
sdm_approved <- lagsarlm(
  approved_density ~ median_income + pct_black + pop_density,
  data = regression_data,
  listw = reg_lw_q,
  Durbin = TRUE,
  zero.policy = TRUE
)

# Installed
sdm_installed <- lagsarlm(
  installed_density ~ median_income + pct_black + pop_density,
  data = regression_data,
  listw = reg_lw_q,
  Durbin = TRUE,
  zero.policy = TRUE
)

# Look at regression output.
summary(sdm_proposed)
summary(sdm_approved)
summary(sdm_installed)

# Conduct Global Moran's I test on SDM residuals to check for spatial autocorrelation.

# Proposed
moran.test(
  residuals(sdm_proposed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Approved
moran.test(
  residuals(sdm_approved),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Installed
moran.test(
  residuals(sdm_installed),
  reg_lw_q,
  zero.policy = TRUE,
  alternative = "two.sided"
)

# Calculate and summarize direct, indirect, and total effects for SDM with 1000 simulations.

# Proposed
sdm_impacts_proposed <- impacts(
  sdm_proposed,
  listw = reg_lw_q,
  R = 1000
)
summary(sdm_impacts_proposed, zstats = TRUE, short = TRUE)

# Approved
sdm_impacts_approved <- impacts(
  sdm_approved,
  listw = reg_lw_q,
  R = 1000
)
summary(sdm_impacts_approved, zstats = TRUE, short = TRUE)

# Installed
sdm_impacts_installed <- impacts(
  sdm_installed,
  listw = reg_lw_q,
  R = 1000
)
summary(sdm_impacts_installed, zstats = TRUE, short = TRUE)

# Compare AIC across all four model specifications for model selection.

# Proposed
AIC(ols_proposed, sem_proposed, slm_proposed, sdm_proposed)

# Approved
AIC(ols_approved, sem_approved, slm_approved, sdm_approved)

# Installed
AIC(ols_installed, sem_installed, slm_installed, sdm_installed)