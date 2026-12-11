# Storm Pulse Through the Van Duzen River Watershed

**Author:** Jacob Bates  
**Institution:** San Diego State University  
**Course:** GEOG 576 - Advanced Watershed Analysis  
**Instructor:** Dr. Justin Bissell  
**Semester:** Fall 2026  
**Project date:** December 8, 2026

## Project Overview

This project examines the timing and downstream
propagation of a storm precipitation pulse through
the Van Duzen River watershed in northern California.

Observed precipitation and stream discharge are
combined with a synthetic stream network, a basin-wide
runoff coefficient, and simplified length-based routing
to visualize the progression of effective precipitation
through the connected watershed network.

The final visualization synchronizes the spatial storm
pulse with effective precipitation and observed discharge
using a common hourly time index.

## Study Area and Selected Event

- Watershed: Van Duzen River, California
- USGS streamgage: 11478500
- Drainage area: 572.81 square kilometers
- Precipitation station: Bridgeville (BGV)
- CDEC precipitation sensor: 16
- Coordinate reference system: NAD83 / UTM Zone 10N
- EPSG code: 26910
- Synthetic stream network: 33,828 reaches
- Strahler stream orders: 1 through 8
- Event start: January 17, 2016, 09:00 UTC
- Event end: January 18, 2016, 22:00 UTC
- Temporal resolution: One hour

## Principal Results

| Metric | Result |
|---|---:|
| Total observed precipitation | 86.36 mm |
| Maximum hourly precipitation | 12.192 mm/hr |
| Peak observed discharge | 911.09 m3/s |
| Observed precipitation-to-discharge peak lag | 11 hours |
| Basin-wide runoff coefficient | 0.6915 |
| Total calculated effective precipitation | 59.72 mm |
| Maximum effective precipitation | 8.43 mm/hr |
| Maximum assumed cumulative travel time | 11 hours |

The maximum cumulative travel time was established
using the observed precipitation-to-discharge peak lag.
Agreement between these values is therefore a consequence
of the routing assumption rather than independent model
validation.

## Project Report and Animation

- [Complete scientific report](index.html)
- [Quarto report source](index.qmd)
- [Final storm-pulse animation](outputs/VanDuzen_Storm_Pulse_Animation.mp4)
- [Representative animation frame](figures/VanDuzen_Storm_Pulse_Static_Test_Hr_11.jpg)

The complete report includes the methodology, scientific
figures, quantitative results, animation, assumptions,
limitations, and data-source documentation.

## Repository Organization

| Location | Contents |
|---|---|
| `index.qmd` | Executable Quarto report source |
| `index.html` | Rendered scientific report |
| `README.md` | Project overview and reproduction instructions |
| `R/` | Data preparation, verification, analysis, routing, plotting, and animation scripts |
| `data/` | Spatial and hydrological datasets |
| `outputs/` | Final animation and event metrics |
| `figures/` | Supporting static scientific visualizations |

## Data Sources

### United States Geological Survey

Elevation data were obtained through the USGS National
Map LiDAR Explorer. A 1-meter-resolution DEM was used
to delineate the watershed and derive the synthetic
stream network.

The processed spatial data are supplied in the accompanying
GeoPackage.

Source: https://apps.nationalmap.gov/lidar-explorer/

Observed discharge was obtained from USGS streamgage
11478500 on the Van Duzen River.

Source: https://waterdata.usgs.gov/

### California Data Exchange Center

Precipitation observations were obtained from the
Bridgeville station (BGV), sensor 16.

Source: https://cdec.water.ca.gov/

Original data sources are acknowledged throughout the
scientific report. Third-party source data remain subject
to their applicable data-use and redistribution conditions.


## Data Use and Attribution

USGS-produced data are generally in the public domain.
Third-party materials remain subject to applicable source terms.

California's precipitation data catalog identifies no
restrictions on public use of the cataloged precipitation data.

Official source policies and information:

- [USGS Copyrights and Credits](https://www.usgs.gov/information-policies-and-instructions/copyrights-and-credits)
- [USGS Attribution Policy](https://www.usgs.gov/information-policies-and-instructions/acknowledging-or-crediting-usgs)
- [California Precipitation Data Catalog](https://publish.data.ca.gov/dataset/california-precipitation-data-federated)

Source attribution is retained throughout the project.
No blanket license is asserted over third-party datasets.

## Spatial Data Preparation

ArcGIS Pro was used for DEM preparation, hydrological
processing, watershed delineation, synthetic stream-network
extraction, Strahler ordering, and reach attribution.

The stream extraction threshold was 9,000 contributing
1-square-meter raster cells.

The final GeoPackage contains three spatial layers:

- `watershed_boundary`
- `reaches`
- `gage`

Reach attributes include unique reach identifiers,
upstream and downstream node identifiers, Strahler order,
reach length, endpoint elevations, and calculated slope.

The supplied GeoPackage serves as the spatial input
for reproducing the R-based hydrological analysis,
network routing, and storm-pulse visualization.
The original raw DEM is not included.

## Software Requirements

The project was developed using:

- ArcGIS Pro
- R
- RStudio
- Quarto

Principal R packages include:

- sf
- igraph
- ggplot2
- data.table
- scales
- patchwork
- ggspatial
- cowplot
- ragg
- av
- knitr
- rmarkdown
- quarto

## Reproduction Instructions

### 1. Download the repository

Download the complete repository and extract it
into a local project directory.

Open RStudio and set the working directory to the
repository root, which contains index.qmd and the
R, data, outputs, and figures subdirectories.

### 2. Install the required R packages

```r
install.packages(c(
  "sf", "igraph", "ggplot2", "data.table",
  "scales", "patchwork", "ggspatial",
  "cowplot", "ragg", "av", "knitr",
  "rmarkdown", "quarto"
))
```

A working Quarto installation is also required.

### 3. Extract compressed datasets

Three larger datasets are distributed as losslessly
compressed ZIP archives.

Run the following from the repository root:

```r
archives <- list.files(
  "data",
  pattern = "[.]zip$",
  full.names = TRUE
)

for (archive in archives) {
  unzip(
    archive,
    exdir = "data",
    overwrite = FALSE
  )
}
```

The extracted datasets retain the original file contents.
Each archive was verified against its original dataset
using matching MD5 checksums.

### 4. Verify the supplied spatial data

Run the following scripts from the repository root:

```r
source("R/VanDuzen_GeoPackage_Verification.R")
source("R/VanDuzen_Watershed_Boundary_Verification.R")
source("R/VanDuzen_Spatial_Containment_Verification.R")
source("R/VanDuzen_Network_Connectivity_Validation.R")
```

These scripts inspect the spatial layers, coordinate
reference systems, watershed geometry, reach attributes,
spatial containment, and network connectivity.

### 5. Reproduce the hydrological analysis

Starting with the supplied prepared observations and
validated spatial data, execute the following scripts
in the indicated order.

```r
source("R/VanDuzen_January_2016_Hourly_Event_Data.R")

source("R/Hydrograph_VanDuzen_January_2016_Individual_Precipitation_Pulse.R")

source("R/VanDuzen_Effective_Precipitation.R")

source("R/VanDuzen_Network_Travel_Time_Analysis.R")

source("R/VanDuzen_Network_Pulse_Routing.R")

source("R/VanDuzen_Storm_Pulse_Animation.R")
```

The scripts use repository-relative paths.
Generated datasets, figures, and animation outputs
are saved in their corresponding subdirectories.
Existing generated outputs may be replaced during
reproduction. The original ZIP archives are retained.

### 6. Render the scientific report

The supplied representative animation frame is used
as a static fallback within the report.

With the required datasets extracted and the supporting
outputs available, render the report in RStudio:

```r
quarto::quarto_render(
  input = "index.qmd"
)
```

Open the resulting index.html file in a web browser.

The supplied report and animation can also be viewed
without executing the R analysis.

## Model Assumptions and Limitations

- One selected storm is analyzed.
- One precipitation station represents basin-wide rainfall.
- Effective precipitation is calculated using a single basin-wide runoff coefficient.
- Baseflow is estimated using a simplified constrained linear separation.
- The selected event does not encompass the complete discharge recession.
- Reach travel time is proportional to reach length.
- Cumulative travel time follows the longest upstream travel-time path at junctions.
- Cumulative delays are rounded for hourly precipitation-signal lookup.
- The travel-time coefficient is an effective modeling assumption, not measured physical velocity.
- Modeled pulse intensity is not reach-scale stream discharge.
- The discharge hydrograph represents observed discharge only.
- The model does not simulate flood depth or two-dimensional inundation.

## Published Resources

- [Complete scientific report](https://j-bates-lab.github.io/van-duzen-storm-pulse/)
- [Public GitHub repository](https://github.com/j-bates-lab/van-duzen-storm-pulse)
- [Zenodo permanent archive — Version v1.0.0](https://zenodo.org/records/25099600)
- [Version-specific DOI: 10.5281/zenodo.25099600](https://doi.org/10.5281/zenodo.25099600)
- [All-versions DOI: 10.5281/zenodo.25099599](https://doi.org/10.5281/zenodo.25099599)

The GitHub repository serves as the active project repository.
Zenodo preserves the released version as a permanent,
citable scientific archive.

## Acknowledgments

This project was completed for GEOG 576 - Advanced
Watershed Analysis at San Diego State University
under the instruction of Dr. Justin Bissell.

Hydrological and elevation data sources are acknowledged
to the United States Geological Survey and the
California Data Exchange Center.
