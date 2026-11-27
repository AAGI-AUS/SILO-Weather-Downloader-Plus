# SILO Weather Downloader+

SILO Weather Downloader+ is an R Shiny application for downloading, validating and exporting Australian climate datasets from the Queensland Government SILO (Scientific Information for Land Owners) database.

This application was predominantly developed using M365 Copilot chat prompts with much interaction and editing for occasional responses with incomplete code blocks, syntax errors, and outright hallucinations regarding baseline code references.

---

## Overview

SILO Weather Downloader+ provides a user-friendly workflow for accessing:
 
- SILO Patched Point station weather data
- SILO Grid Point (Data Drill) weather data
- Standard ASCII (`.txt`) outputs
- APSIM (`.sim`) outputs

The application combines climate data retrieval, GIS visualisation, QA assessment and export functionality into a single workflow suitable for:

- Agricultural research
- Environmental modelling
- APSIM workflows
- Climate analysis (not suitable for climate change analysis)
- Spatial decision support
- GIS applications

---

## Main Interface

![Main Interface](figures/main_interface.png)

---

## Key Features

### Multiple Input Methods

- Manual site entry
- CSV point import
- Zipped shapefile import
- Point and polygon support
- Automatic polygon centroid generation
 
![Input Methods](figures/input_methods.png)<br>
*Figure 2: Manual entry and file upload workflow.*

#### Input columns

Column names are not case-sensitive.

| Content | Accepted column names | Required |
|---------|-----------------------|----------|
| Latitude (decimal degrees) | `lat`, `latitude` | Yes |
| Longitude (decimal degrees) | `lon`, `longitude`, `long` | Yes |
| Site name | `id`, `site_name`, `site`, `name` (in that order) | No, auto-generated as `site_1`, `site_2` ... |
| Trial details, copied to the summary CSV | `site_year`, `sowing_date`, `harvest_date` | No |

The latitude and longitude names apply to CSV files. Zipped shapefiles take coordinates from their geometry.

Example:

```text
site_name,site_year,latitude,longitude,sowing_date,harvest_date
Narrabri,2013,-30.20858,149.58883,2013-05-17,2013-10-24
```

---

### Interactive Mapping

- Leaflet-based map interface
- Multiple basemap options
- State boundaries and state labels
- Dynamic layer controls in a collapsible **Layer Guide** (top right), matching the **Map Guide**
- Site, station and link QA details visualisation

![Interactive Map](figures/interactive_map.png)<br>
*Figure 3: Interactive map displaying input sites and matched stations.*

---

### Nearest Station Matching

Each site is automatically linked to the nearest SILO Patched Point station using geographic distance calculations.

The application automatically:
- Identifies nearest stations
- Calculates site-to-station distance
- Stores station metadata
- Generates QA outputs

![Nearest Station](figures/station_matching.png)<br>
*Figure 4. Site-to-station matching and QA links.*

---

### Quality Assurance (QA) Mode

QA Mode provides enhanced visual validation tools.

Features include:
- Distance labels
- Colour-coded link assessment
- Elevation comparison
- Interactive inspection tools
- Request URL traceability

| Distance | Assessment |
|-----------|------------|
| < 5 km | Good |
| 5-10 km | Moderate |
| > 10 km | Large |

![QA Mode](figures/qa_mode.png)<br>
*Figure 5. QA mode showing distance assessment links.*

---

### Colourblind Safe Mode

An alternative visual palette based on the Okabe-Ito colour scheme is available.

Colours:
- Blue
- Orange
- Purple

This improves accessibility for colour vision deficiencies.

![Colourblind Mode](figures/colourblind_mode.png)<br>
*Figure 6. Colourblind-safe visualisation mode.*

---

### Output Directory

Set the output folder in the **Output directory** box in either way:
- Type or paste a path. Windows (`C:\Data\Weather`), forward-slash (`C:/Data/Weather`, `/home/user/weather`), doubled-backslash and quoted paths are all accepted, including network paths.
- Click **Browse...** to the left of the box. The system **Select folder** window opens at the folder shown in the box. Choose a folder (or create one) and click **Select Folder**.

Saved file paths use the style of the computer running the app (`\` on Windows, `/` on Mac and Linux). Request URLs are standard web addresses.

The folder window works when the app runs on your own computer, and the app waits while it is open. If the app is hosted elsewhere, paste the path instead.

---

### Download Resume Support

Large downloads can be resumed automatically. Completed sites are tracked using:
```text
silo_download_manifest.csv
```

If processing is interrupted:
1. Re-open the application.
2. Use the same settings.
3. Run the download again.
4. Previously completed sites are skipped.

A site is recorded as completed only when all requested files were saved. Sites are matched on file name key, coordinates, dates, format and data source. Manifests created by earlier versions do not store coordinates, so those sites are downloaded again.

---

## Supported Outputs

### Weather Files

```text
Grid point (site) Standard Format: SiteName_Year_site.txt
Patched point (station) Standard Format: SiteName_Year__StationName_number.txt

Grid point (site) APSIM Format: SiteName_Year_site.sim
Patched point (station) APSIM Format: SiteName_Year__StationName_number.sim
```

File naming rules:
- Spaces become underscores and other special characters are removed (`Spring Ridge` becomes `Spring_Ridge`).
- The year is included when a `site_year` column is provided.
- Repeated names are numbered in input order (`Tamworth_2014_1`, `Tamworth_2014_2`). Reordering or adding rows can change these numbers.
- The summary CSV keeps the original site name (`site_name`) and the file name key (`file_key`).

### Summary Outputs
- Summary CSV
- Download manifest
- Error log

The summary CSV (`silo_station_summary.csv`) holds one row per site, format and date range:
- A later run with the same site, location, format and dates updates the row. For example, a patch point run followed by a grid point run gives one row listing both files.
- `start_date` and `end_date` show the date range. `datatype` (`patch`, `drill` for grid point, or `both`) shows which files the row lists. It is `NA` if no file was saved.
- If a new download fails, the row keeps the earlier file path while that file still exists. The failure is recorded in `error_log.txt`.
- A different format or date range adds a separate row.
- Close the file before running. If it cannot be written, the app shows a message and the sites are downloaded again on the next run.
- Saving the file from Excel can change date or number formats, so later runs may add new rows instead of updating.
- A summary file with different columns (from an earlier version) is renamed with `_old` and a new file is started.

### GIS Outputs
- GeoPackage (.gpkg): accessible using ArcMap, ArcGIS Pro, QGIS, MapInfo Pro, CadCorp etc.

GeoPackage layers include:
- Input points
- Input polygons
- Polygon centroids
- Grid points
- Patched point stations
- Site-to-station links
- Australian state boundaries

![GIS GeoPackage Output](figures/gpkg_output.png)<br>
*Figure 7. GeoPackage outputs loaded into ArcGIS Pro.*

---

## Output Folder Structure

```text
output_directory/

├── standard/
│   ├── patch/
│   │   └── SiteName_Year__StationName_StationID.txt
│   │
│   └── grid/
│       └── SiteName_Year_site.txt
│
├── apsim/
│   ├── patch/
│   │   └── SiteName_Year__StationName_StationID.sim
│   │
│   └── grid/
│       └── SiteName_Year_site.sim
│
├── silo_station_summary.csv
├── silo_download_manifest.csv
└── error_log.txt
```

---

## Workflow

```text
Add Sites
     ↓
Review Map
     ↓
Select Format
     ↓
Select Data Source
     ↓
Choose Dates
     ↓
Run Download
     ↓
QA Review
     ↓
Export Outputs
```

---

## Installation

### Required R Packages

```r
required_pkgs <- c(
  "shiny",
  "leaflet",
  "sf",
  "readr",
  "dplyr",
  "httr",
  "rnaturalearth",
  "terra",
  "later"
)
```

### Run Application

```r
shiny::runApp("app.R")
```

---

## Data Source

Queensland Government SILO Climate Database

[Longpaddock SILO](https://www.longpaddock.qld.gov.au/silo/)

SILO provides Australian climate data from 1889 to present and supports a wide range of agricultural, environmental and climate modelling applications.

---


## License

SILO data products are distributed under:

**Creative Commons Attribution 4.0 International ([CC BY 4.0](https://creativecommons.org/licenses/by/4.0/))**

Users should acknowledge SILO as the original data source.

---

## Authors

**Robert Armstrong**  
Data Science Collaborative Research Platform<br>
Research Platform Fellow<br>
The University of Queensland

---

## Acknowledgements

This application was developed with the assistance of The University of Queensland Enterprise M365 Copilot.

This application extends prior work developed within:
- INVITA-R
- INVITA Data Management workflows
- AAGI Spatial Platform initiatives

---

## Screenshots

| Screenshot | Description |
|------------|-------------|
| main_interface.png | Main application window |
| input_methods.png | Point and file inputs |
| map_view.png | Interactive map |
| station_matching.png | Station matching workflow |
| qa_mode.png | QA visualisation |
| colourblind_mode.png | Accessibility mode |
| gpkg_output.png | GIS results in QGIS |

