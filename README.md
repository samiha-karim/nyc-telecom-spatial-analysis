# nyc-telecom-spatial-analysis
## Spatial Analysis of Telecommunications Infrastructure Development and Neighborhood Characteristics in NYC

This study examines the spatial distribution of telecommunications infrastructure development and neighborhood socioeconomic indicators in New York City. This matters in a policy context because examining these structures can provide insight on whether telecommunications infrastructure deployment is equitable across NYC neighborhoods. 

### Data Sources

NYC OpenData

https://data.cityofnewyork.us/City-Government/Mobile-Telecommunications-Franchise-Pole-Reservati/tbgj-tdd6/about_data

NYC Department of City Planning

https://data.cityofnewyork.us/City-Government/2020-Census-Tracts/63ge-mke6/about_data

U.S. Census Bureau (ACS)

https://data.census.gov/table/ACSDT1Y2022.B03002
https://data.census.gov/table/ACSDT1Y2025.B19013?q=B19013:+Median+Household+Income+in+the+Past+12+Months+(in+2025+Inflation-Adjusted+Dollars) 

### Methods

- Kernel density estimation (KDE)
- Quadrat analysis
- Global Moran's I
- Local Moran's I (LISA)
- Ordinary least squares (OLS) regression
- Spatial error and spatial lag regression models
- Spatial Durbin modeling
- Direct, indirect, and total impact analysis

### Software and Packages

The spatial analysis in this report was conducted in R. The packages used include sf, spatstat, dplyr, ggplot2, tmap, tidyr, spdep, spatialreg, and e1071.

### Repository Contents

https://github.com/samiha-karim/nyc-telecom-spatial-analysis

R script containing the data processing, analysis, modeling, and visualization workflow

Data files used in the analysis
