# -------------------------------------------------------
# SILO Weather Downloader+ (Shiny App)
# Authors: UQ Enterprise M365 Copilot and Robert Armstrong (UQ)
# Date: June 2026
# Extends and enhances prior R function and Python download developments under: 
# - https://github.com/AAGI-Org-AU/invita-scripts/tree/main/scripts/INVITA-UQ/invitaR
# - https://github.com/AAGI-Org-AU/invita-scripts/tree/main/scripts/INVITA-UQ/invita-data-management/silo_station_data
# Data source: https://www.longpaddock.qld.gov.au/silo/point-data/
# Data type: Allows export of Patched Point station data and Grid Point data (formerly known as Data Drill) in Standard (.txt) or APSIM (.sim) formats
# -------------------------------------------------------


# -------------------------------------------------------
# Package setup: automatically installs missing packages
# -------------------------------------------------------
required_pkgs <- c("shiny", "leaflet", "sf", "readr", "dplyr", "httr", "rnaturalearth", "terra", "later")

missing_pkgs <- setdiff(
  required_pkgs,
  rownames(installed.packages())
)

if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, dependencies = TRUE)
}


library(shiny)
library(leaflet)
library(sf)
library(readr)
library(dplyr)
library(httr)
library(rnaturalearth)
library(later)


# -------------------------------------------------------
# Parameters / Constants (API endpoints and defaults)
# Obtain initial list of all Patched Point stations within
# 10,000km radius of Alice Springs Post Office (station 15540)
# -------------------------------------------------------
	SILO_BASE_URL <- "https://www.longpaddock.qld.gov.au/cgi-bin/silo"
	PATCH_URL <- paste0(SILO_BASE_URL, "/PatchedPointDataset.php")
	DRILL_URL <- paste0(SILO_BASE_URL, "/DataDrillDataset.php")

	INIT_STATION <- "15540"
	RADIUS_KM <- 10000

# -------------------------------------------------------
# Utility functions
# -------------------------------------------------------

# Compute distance (km) between two lat/lon points using Haversine formula
	dist_km <- function(lat1, lon1, lat2, lon2) {
	  rad <- pi/180
	  lat1 <- lat1 * rad; lon1 <- lon1 * rad
	  lat2 <- lat2 * rad; lon2 <- lon2 * rad
	  dlat <- lat2 - lat1
	  dlon <- lon2 - lon1
	  a <- sin(dlat/2)^2 + cos(lat1)*cos(lat2)*sin(dlon/2)^2
	  6371 * 2 * atan2(sqrt(a), sqrt(1-a))
	}

# Clean station/site names for file-safe output
	clean_name <- function(x) {
	  x <- trimws(x)
	  x <- gsub("\\s+", "_", x)
	  x <- gsub("[^A-Za-z0-9_]", "", x)
	  x
	}

# Tidy a typed or pasted folder or file path
# - Accepts Windows (\ or \\) and forward-slash (R, Linux) styles, with or without quotes
# - Returns single forward slashes, which R reads on every system
# - Keeps the leading // of a network path; missing values stay NA
	clean_path <- function(x) {
	  x <- trimws(as.character(x))
	  x <- trimws(sub("^([\"'])(.*)\\1$", "\\2", x))
	  x <- gsub("\\", "/", x, fixed = TRUE)
	  x <- gsub("\\", "/", path.expand(x), fixed = TRUE)
	  network <- grepl("^//", x)
	  x <- gsub("/{2,}", "/", x)
	  x[network] <- paste0("/", x[network])
	  sub("([^/:])/$", "\\1", x)
	}

# The same path in the style of this computer (\ on Windows, / elsewhere)
	native_path <- function(x) {
	  x <- clean_path(x)
	  if (.Platform$OS.type == "windows") gsub("/", "\\", x, fixed = TRUE) else x
	}

# Where the folder window opens: the folder in the box, its nearest existing parent, or Home
	start_folder <- function(x) {
	  x <- clean_path(x)
	  while (!is.na(x) && nzchar(x) && !dir.exists(x) && dirname(x) != x) {
		x <- dirname(x)
	  }
	  if (!is.na(x) && x != "." && dir.exists(x)) x else clean_path("~")
	}

# Open the system "Select folder" window; returns the folder, or NULL if cancelled
# - A hidden always-on-top parent keeps the window in front of the browser
	choose_folder <- function(start) {
	  owner <- tcltk::tktoplevel()
	  on.exit(tcltk::tkdestroy(owner))
	  tcltk::tkwm.withdraw(owner)
	  tcltk::tcl("wm", "attributes", owner, "-topmost", 1)

	  chosen <- tcltk::tclvalue(tcltk::tkchooseDirectory(
		parent = owner,
		initialdir = start,
		mustexist = TRUE,
		title = "Select the output directory"
	  ))

	  if (nzchar(chosen)) chosen else NULL
	}

# Accepted input column names (matched case-insensitively, in priority order)
	ID_ALIASES  <- c("id", "site_name", "site", "name")
	LAT_ALIASES <- c("lat", "latitude")
	LON_ALIASES <- c("lon", "longitude", "long")

# Optional trial columns carried through to the summary CSV
	EXTRA_COLS <- c("site_year", "sowing_date", "harvest_date")

# Return the actual column name matching the first alias found (or NULL)
	find_col <- function(df, aliases) {
	  hit <- match(aliases, tolower(trimws(names(df))))
	  hit <- hit[!is.na(hit)]
	  if (length(hit) == 0) return(NULL)
	  names(df)[hit[1]]
	}

# Standardise site columns of an uploaded dataset
# - 'id' is filled row by row from id, site_name, site, then name
# - Optional trial columns are stored as text so uploads can be combined
	standardise_sites <- function(df) {
	  id <- rep(NA_character_, nrow(df))

	  for (alias in ID_ALIASES) {
		col <- find_col(df, alias)
		if (is.null(col)) next
		val <- trimws(as.character(df[[col]]))
		val[val %in% ""] <- NA
		id[is.na(id)] <- val[is.na(id)]
	  }

	  # Remove 'ID', 'Id' etc. (GeoPackage field names are case-insensitive)
	  for (col in names(df)[tolower(names(df)) == "id"]) df[[col]] <- NULL
	  df$id <- id

	  for (target in EXTRA_COLS) {
		col <- find_col(df, target)
		if (is.null(col)) next
		val <- as.character(df[[col]])
		if (col != target) df[[col]] <- NULL
		df[[target]] <- val
	  }

	  df
	}

# Remove rows that repeat the same site, location, trial details and source
	drop_duplicate_sites <- function(x) {
	  cols <- intersect(c("id", "lat", "lon", EXTRA_COLS, "source"), names(x))
	  x[!duplicated(as.data.frame(x)[, cols, drop = FALSE]), ]
	}

# Build a unique, file-safe key per site: SiteName_Year, numbered only on clashes
# - Comparison ignores case because Windows file names are case-insensitive
	make_file_keys <- function(id, site_year = NULL) {
	  key <- clean_name(id)
	  key[is.na(key) | key == ""] <- "site"

	  if (!is.null(site_year)) {
		year <- clean_name(as.character(site_year))
		has_year <- !is.na(year) & year != ""
		key[has_year] <- paste0(key[has_year], "_", year[has_year])
	  }

	  lower <- tolower(key)
	  clash <- lower %in% lower[duplicated(lower)]
	  used <- lower[!clash]
	  n <- list()

	  for (i in which(clash)) {
		k <- if (is.null(n[[lower[i]]])) 0 else n[[lower[i]]]
		repeat {
		  k <- k + 1
		  candidate <- paste0(key[i], "_", k)
		  if (!tolower(candidate) %in% used) break
		}
		n[[lower[i]]] <- k
		used <- c(used, tolower(candidate))
		key[i] <- candidate
	  }

	  key
	}

# Summary CSV columns stored as numbers (all others are text)
	SUMMARY_NUMERIC <- c(
	  "lat", "lon", "site_elev_m", "station_elev_m",
	  "station_lat_dd", "station_lon_dd", "dist_km"
	)

# Data source listed in a summary row, based on the files it points to
	listed_datatype <- function(row) {
	  has_patch <- !is.na(row$patch_file_path)
	  has_drill <- !is.na(row$drill_file_path)

	  if (has_patch && has_drill) return("both")
	  if (has_patch) return("patch")
	  if (has_drill) return("drill")
	  NA_character_
	}

# Add or update one site row in the summary CSV (one row per site)
# - A row matches on site key, location, format and date range
# - On a match, files and URLs from earlier runs are kept where this run has none
# - An existing summary with different columns is renamed (kept as a backup)
# - Returns the saved row; raises an error if the file cannot be written
	update_summary <- function(res, summary_file) {

	  # Use consistent column types
	  for (col in names(res)) {
		res[[col]] <- if (col %in% SUMMARY_NUMERIC) as.numeric(res[[col]]) else
		  as.character(res[[col]])
	  }

	  summary_tbl <- NULL

	  if (file.exists(summary_file) && file.size(summary_file) > 0) {

		header <- names(read.csv(summary_file, nrows = 1, check.names = FALSE))

		if (identical(header, names(res))) {

		  summary_tbl <- read.csv(
			summary_file,
			colClasses = "character",
			check.names = FALSE
		  )

		  for (col in SUMMARY_NUMERIC) {
			summary_tbl[[col]] <- suppressWarnings(as.numeric(summary_tbl[[col]]))
		  }

		  # Rows saved by earlier versions may hold mixed or doubled slashes
		  for (col in c("patch_file_path", "drill_file_path")) {
		    summary_tbl[[col]] <- native_path(summary_tbl[[col]])
		  }

		} else {

		  renamed <- file.rename(
			summary_file,
			sub("\\.csv$", format(Sys.time(), "_%Y%m%d_%H%M%S_old.csv"), summary_file)
		  )

		  if (!renamed) stop("Could not back up the existing summary file")
		}
	  }

	  # which() ignores NA comparisons
	  hits <- if (is.null(summary_tbl)) integer(0) else which(
		summary_tbl$file_key == res$file_key &
		abs(summary_tbl$lat - res$lat) < 1e-6 &
		abs(summary_tbl$lon - res$lon) < 1e-6 &
		summary_tbl$format == res$format &
		summary_tbl$start_date == res$start_date &
		summary_tbl$end_date == res$end_date
	  )

	  if (length(hits) > 0) {

		previous <- summary_tbl[hits[1], ]

		for (type in c("patch", "drill")) {
		  path_col <- paste0(type, "_file_path")
		  url_col <- paste0(type, "_url")

		  # Keep an earlier file (if it still exists) and the URL that produced it
		  if (is.na(res[[path_col]]) && !is.na(previous[[path_col]]) &&
			  file.exists(previous[[path_col]])) {
			res[[path_col]] <- previous[[path_col]]
			res[[url_col]] <- previous[[url_col]]
		  }

		  if (is.na(res[[url_col]])) res[[url_col]] <- previous[[url_col]]
		}

		if (is.na(res$site_elev_m)) res$site_elev_m <- previous$site_elev_m
	  }

	  res$datatype <- listed_datatype(res)

	  if (length(hits) > 0) {
		summary_tbl[hits[1], ] <- res
		if (length(hits) > 1) summary_tbl <- summary_tbl[-hits[-1], ]
	  } else {
		summary_tbl <- rbind(summary_tbl, res)
	  }

	  # Write to a temporary file first, then replace the summary
	  tmp_file <- paste0(summary_file, ".tmp")
	  on.exit(unlink(tmp_file))
	  write.csv(summary_tbl, tmp_file, row.names = FALSE)

	  if (!suppressWarnings(file.copy(tmp_file, summary_file, overwrite = TRUE))) {
		stop("Could not write ", summary_file)
	  }

	  res
	}

# -------------------------------------------------------
# Fetch SILO station catalogue
# Calls SILO API to retrieve nearby stations relative to INIT_STATION
# -------------------------------------------------------
	fetch_stations <- function() {
	  url <- paste0(
		PATCH_URL,
		"?format=near&station=", INIT_STATION,
		"&radius=", RADIUS_KM
	  )

	  r <- GET(url)
	  txt <- content(r, "text")
	  
	  # Validate fetch station response
	  lines <- strsplit(txt, "\n")[[1]][-1]

	if (length(lines) <= 1) {
	  showNotification(
		"SILO service unavailable (try again later)",
		type = "error"
	  )
	  return(NULL)
	}

	  df <- suppressWarnings(
		read.table(
		  text = lines,
		  sep = "|",
		  stringsAsFactors = FALSE,
		  fill = TRUE,        # handle uneven rows
		  quote = "",         # disable quote parsing
		  comment.char = "",  # avoid comment parsing issues
		  blank.lines.skip = TRUE
		)
	  )


	  colnames(df) <- c(
		"StationID","StationName","Latitude","Longitude",
		"State","Elevation","Dist"
	  )

	  df$Latitude <- as.numeric(df$Latitude)
	  df$Longitude <- as.numeric(df$Longitude)

	  df
	}

# -------------------------------------------------------
# Defines the full user interface layout for the Shiny app
# -------------------------------------------------------

# -----------------------------------------------------
# JavaScript for the map's "Layer Guide" (right side)
# - Adds headings and turns the Leaflet layer control into a collapsible panel
# - Attached with htmlwidgets::onRender, so it runs once the map has been drawn
# - Headings sit beside the layer lists, which Leaflet empties when it redraws
# -----------------------------------------------------
LAYER_GUIDE_JS <- "
function(el, x) {

  var ctrl = el.querySelector('.leaflet-control-layers');

  // prevent duplicate injection
  if (!ctrl || ctrl.classList.contains('layer-guide-ready')) return;
  ctrl.classList.add('layer-guide-ready');

  var list = ctrl.querySelector('.leaflet-control-layers-list');

  function addHeading(selector, text, margin) {
	var target = list.querySelector(selector);
	if (!target) return;

	var heading = document.createElement('div');
	heading.className = 'layer-guide-subheading';
	heading.innerHTML = '<b>' + text + '</b>';
	heading.style.margin = margin;
	heading.style.color = '#2c7fb8';

	list.insertBefore(heading, target);
  }

  // Headings for the base map and overlay layers
  addHeading('.leaflet-control-layers-base', '🗺️ Base Maps', '4px 0 2px 0');
  addHeading('.leaflet-control-layers-overlays', '📦 I/O Layers', '6px 0 2px 0');

  // Wrap control in collapsible panel
  var body = document.createElement('div');
  body.className = 'layer-guide-body';
  body.appendChild(list);

  var header = document.createElement('div');
  header.className = 'layer-guide-header';
  header.innerHTML = '🗂️ Layer Guide <span class=\"arrow\">▼</span>';

  header.onclick = function() {
	$(body).slideToggle(150);
	var arrow = header.querySelector('.arrow');
	arrow.textContent = (arrow.textContent === '▼') ? '▲' : '▼';
  };

  ctrl.innerHTML = '';
  ctrl.appendChild(header);
  ctrl.appendChild(body);
}
"

ui <- fluidPage(

	fluidRow(

	  # App title (left side)
	  column(
		width = 8,
		tags$h2("SILO Weather Downloader+")
	  ),

	  # AAGI project logo (right side)
	  column(
		width = 4,
		align = "right",

		tags$img(
		  src = "AAGI_logo.png",
		  style = "height:60px; margin-top:10px;"
		)
	  )
	),
   
# -------------------------------------------------------
# Global HTML head content (CSS + JS)
# Used for styling and UI behaviour enhancements
# -------------------------------------------------------
   
	tags$head(
	
	  # External stylesheet for icons (Font Awesome)
	  tags$link(
		rel = "stylesheet",
		href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"
	  ),
	  
	  # Custom CSS styling for tooltips and map UI
	  tags$style(HTML("
	    /* Icon used for inline help tooltips */
		.tooltip-icon {
		  display: inline-block;
		  margin-left: 4px;
		  color: #2c7fb8;
		  cursor: pointer;
		  font-size: 13px;
		  font-weight: bold;
		  line-height: 1;
		  vertical-align: middle;
		}

		/* Container for custom tooltip behaviour */
		.custom-tooltip {
		  position: relative;
		  display: inline-block;
		  width: 100%;
		}

		/* Hidden tooltip content */
		.custom-tooltip .tooltip-text {
		  visibility: hidden;
		  opacity: 0;
		  transition: opacity 0.2s ease-in-out;

		  background-color: rgba(0,0,0,0.85);
		  color: #fff;
		  text-align: left;

		  padding: 6px 8px;
		  border-radius: 6px;

		  position: absolute;
		  z-index: 999;

		  top: 120%;
		  left: 0;

		  font-size: 12px;
		  line-height: 1.4;
		  width: 180px;
		}

		/* Show tooltip when hovering */
		.custom-tooltip:hover .tooltip-text {
		  visibility: visible;
		  opacity: 1;
		}

		/* Small arrow on tooltip */
		.custom-tooltip .tooltip-text::after {
		  content: '';
		  position: absolute;
		  top: -5px;
		  left: 12px;
		  border-width: 5px;
		  border-style: solid;
		  border-color: transparent transparent rgba(0,0,0,0.85) transparent;
		}
		
		/* Layer Guide wrapper (right side). Styling for Leaflet layer control box */
		.leaflet-control-layers {
		  border-radius: 10px;
		  box-shadow: 0px 3px 8px rgba(0,0,0,0.3);
		  overflow: hidden;

		  /* FIXED WIDTH (match Map Guide) */
		  width: 185px !important;
		  min-width: 185px !important;
		}

		/* Header style - collapsible header for layer panel */
		.layer-guide-header {
		  font-weight: bold;
		  cursor: pointer;
		  color: #2c7fb8;
		  display: flex;
		  justify-content: space-between;
		  align-items: center;
		  font-size: 13px;
		  padding: 3px 8px;
		}

		/* Hidden collapsible content */
		.layer-guide-body {
		  display: none;
		  padding: 5px 8px;
		  font-size: 12px;
		}
		

		/* Align Layer Guide exactly with Map Guide */
		.leaflet-top.leaflet-right .leaflet-control {
		  margin-top: 8px !important;
		}

		/* Tighten spacing inside layer guide */
		.leaflet-control-layers form {
		  margin: 0;
		  padding: 0;
		}

		/* Reduce spacing between items */
		.leaflet-control-layers label {
		  margin-bottom: 2px !important;
		  padding: 2px 4px !important;
		  line-height: 0.5 !important;
		}

		/* Remove extra spacing between groups */
		.leaflet-control-layers-list {
		  line-height: 0.5 !important;
		}

		/* Remove separator gap */
		.leaflet-control-layers-separator {
		  margin: 2px 0 !important;
		}

	  "))

	),


# -----------------------------------------------------
# Main layout (sidebar + map panel)
# -----------------------------------------------------
  sidebarLayout(
  
    # -----------------------------------------------------
    # Sidebar: user inputs and controls
    # -----------------------------------------------------
    sidebarPanel(
	div(
		style = "height: calc(100vh - 120px); overflow-y: auto; padding-right: 10px;",
		
	  # Section: manual point entry
	  tags$b("Manual point input"),
      br(),
	  
	# Site name input - default Gatton Campus, QLD
	tags$label(
	  "Site name (id)",
		tags$i(class = "fa fa-info-circle tooltip-icon",
		title = "Name for your site (e.g. Farm1). This is stored internally as 'id' and is used for file naming, outputs and linking sites"
	  )
	),
      textInput("id", NULL, "Gatton Campus"),
	  
	  # Default latitude input 	  
	  tags$label(
		"Latitude",
		tags$i(class = "fa fa-info-circle tooltip-icon", 
		title = "Decimal degrees (e.g. -27.5558)")
	  ),
	  numericInput("lat", NULL, -27.5558),
	  
	  # Default longitude input  
	  tags$label(
	    "Longitude",
		tags$i(class = "fa fa-info-circle tooltip-icon", 
		title = "Decimal degrees (e.g. 152.3350)")
	  ),
	  numericInput("lon", NULL, 152.3350),

      # Point actions
	  actionButton("add", "Add Point",
	    title = "Add site, lat and lon. Multiple points can be added separately"
	  ),

	  # Point controls
	  actionButton("undo_point", "Undo Last Point"),
	  actionButton("clear_points", "Clear All Points"),

	  br(), br(),

	  # Polygon management (used for shapefile inputs)
	  actionButton("undo_poly", "Undo Last Polygon"),
	  actionButton("clear_polys", "Clear All Polygons"),

      hr(),
      
	  # File upload input (CSV or shapefile ZIP)
	  tags$label(
		"File input (.csv or .zip)",
		tags$i(class = "fa fa-info-circle tooltip-icon", 
		title = "CSV needs lat/latitude and lon/longitude columns; site names are read from id, site_name, site or name. ZIP must contain full shapefile (.shp, .shx, .dbf)")
	  ),
	  fileInput("file", NULL, accept=c(".csv", ".zip")),

      hr(),
	  
	  # Output directory
	  # Browse button joined to the left of the path box (same style as File input)
      tags$label(
        "Output directory",
        `for` = "outdir",
        tags$i(class = "fa fa-info-circle tooltip-icon",
        title = "Type or paste a folder path (Windows or forward slashes, quotes accepted), or click Browse"
        )
      ),
      div(
        class = "input-group",
        div(
          class = "input-group-btn",
          actionButton("outdir_browse", "Browse...")
        ),
        # The editable text box itself, without textInput's own form group
        htmltools::tagQuery(textInput("outdir", NULL, native_path(getwd())))$
          find("input")$
          selectedTags()[[1]]
      ),
      br(),
	  
	  # Output format selection
      selectInput(
        "format",
        "Output format",
        choices = c("standard", "apsim"),
        selected = "standard"
      ),

      # Data source selection
      selectInput(
        "datatype",
        "Data source",
        choices = c(
          "Patch point (station)" = "patch",
          "Grid point (site)" = "drill",
          "Both" = "both"
        ),
        selected = "both"
      ),
	  
	  # Start / end date range 
      dateInput("start","Start date",as.Date("2000-01-01")),
      dateInput("end","End date",Sys.Date()-1),
	  
	  # Required email for SILO API access / correspondence
      textInput("email","Email"),
	  
	checkboxInput(
	  "ignore_manifest",
	  tagList(
		"Force reprocess existing sites",
		tags$i(
		  class = "fa fa-info-circle tooltip-icon",
		  title = "Ignores the download manifest and re-downloads all selected sites even if they were previously completed"
		)
	  ),
	  value = FALSE
	),
	  
	# Input feature toggles	  
	checkboxInput(
	  "qa_mode",
	  tagList(
		"Enable QA Mode",
		tags$i(class = "fa fa-info-circle tooltip-icon",
		title = "Shows distance QA: colours, thicker lines, and labels"
		)
	  ),
	  value = TRUE
	),

	checkboxInput(
	  "show_guide",
	  tagList(
		"Show map guide",
		tags$i(class = "fa fa-info-circle tooltip-icon",
		 title = "Displays legend and interaction guide on the map"
		)
	  ),
	  value = TRUE
	),

	checkboxInput(
	  "cb_mode",
	  tagList(
		"Colourblind-safe mode",
		tags$i(class = "fa fa-info-circle tooltip-icon",
		title = "Switches map colours to colourblind-friendly palette (blue/orange/purple)"
		)
	  ),
	  value = FALSE
	),

	# Run / stop controls
    actionButton("run","Run",class="btn-primary"),
    #actionButton("stop","Stop",class="btn-danger"),
 
	hr(),
	
	# Output download controls
    downloadButton("download","Download Summary CSV",
	  title = "Download a summary CSV including site (id), station, distance, file paths and request URLs"
	  ),

	downloadButton("download_gpkg","Download GIS GeoPackage",
	  title = "Download all layers in a single GeoPackage file (.gpkg)"
	),
	
	hr(),

	tags$b("Output location:"),

	verbatimTextOutput("output_path"),
	
	# Goto output folder
	actionButton(
	  "open_folder",
	  "Open Output Folder",
	  icon = icon("folder-open")
	  )	
	 )
	),

# -------------------------------------------------------
# Main Panel: Map display and user guidance interface
# -------------------------------------------------------
    mainPanel(
	
	# -------------------------------------------------------
	# Leaflet map output
	# - Primary visualisation component
	# - Displays points, stations, links, and GIS layers
	# -------------------------------------------------------
	leafletOutput("map",height=550),

	# -------------------------------------------------------
	# Conditional Map Guide Panel
	# - Only shown when user enables "show_guide"
	# - Provides legend + interaction instructions
	# -------------------------------------------------------
	conditionalPanel(
	  condition = "input.show_guide == true",
	  
	# Floating panel positioned over the map
	absolutePanel(
	  top = 10,
	  left = 70,
	  width = 180,
	  draggable = FALSE,
	  
	  # Styling ensures a semi-transparent, readable overlay
	  style = "background-color: rgba(255,255,255,0.95);
			   padding:10px;
			   border-radius:10px;
			   box-shadow: 0px 3px 8px rgba(0,0,0,0.3);
			   font-size:12px;",

	  tags$div(

	# ---------------------------------------------------
	# Collapsible header for Map Guide
	# - Clicking toggles visibility of guide content
	# ---------------------------------------------------
	tags$div(
	  class = "custom-tooltip",
	  
	  # JavaScript toggle behaviour
	  onclick = "
		var content = this.nextElementSibling;
		var arrow = this.querySelector('.arrow');
		$(content).slideToggle(150);
		arrow.textContent = (arrow.textContent === '▼') ? '▲' : '▼';
	  ",

	  style = "
		font-weight:bold;
		cursor:pointer;
		color:#2c7fb8;
		display:flex;
		justify-content:space-between;
		align-items:center;
		font-size:13px;
	  ",

	  # Header title + expand/collapse arrow
	  tags$span("🗺️ Map Guide"),
	  tags$span("▼", class = "arrow"),

	  # Tooltip shown on hover
	  tags$div(
		class = "tooltip-text",
		"Click to expand / collapse", tags$br(),
		"Sidebar toggle: show / hide"
	  )
	),

        # ---------------------------------------------------
        # Hidden content (expanded when clicked)
        # - Legend + interaction instructions
        # --------------------------------------------------
		tags$div(
		style = "margin-top:5px; display:none;",

		  tags$hr(style="margin:4px 0;"),
		  
		  # Dynamic legend generated in server
		  uiOutput("legend_ui"),

		  tags$br(),
		  
		  # Interaction instructions for users
		  tags$b("Interactions"),
		  tags$ul(
			style = "padding-left:15px; margin:4px 0;",
			tags$li("Hover: info"),
			tags$li("Click site: zoom"),
			tags$li("Click station: linked sites"),
			tags$li("Click line: QA details")
		  )
		)
	  )
	)
  ),


	# -------------------------------------------------------
	# Status output
	# - Displays current processing status or completion message
	# -------------------------------------------------------
	verbatimTextOutput("status"),

	# -------------------------------------------------------
	# Expandable User Guide section
	# - Provides detailed instructions and documentation
	# -------------------------------------------------------

	tags$details(
	
	  style = "margin-top:15px;",

	  tags$summary(
		style = "font-weight:bold; font-size:14px; cursor:pointer;",
		"📘 User Guide (click to expand)"
	  ),

	  tags$div(
		style = "margin-top:10px; font-size:13px;",
				
		# -------------------------------------------------------
		# Quick instructions
		# -------------------------------------------------------
		tags$details(
		  tags$summary("📋 Quick Instructions"),
		  tags$ol(
			tags$li("Add points manually OR upload a CSV or zipped shapefile"),
			tags$li("Choose the output directory: type or paste the folder path, or click Browse"),
			tags$li("Select output format and data source (Patched point, Grid point or Both)"),
			tags$li("Choose date range"),
			tags$li("Enter your email (allows access to API download)"),
			tags$li("Click Run to download data"),
			tags$li(strong("Resume support: "), 
			  "If processing is interrupted, completed sites are recorded in the manifest file and can be skipped automatically when rerun using the same settings."
			  ),
			tags$li(strong("Force reprocess: "), 
			  "Use the 'Force reprocess existing sites' checkbox to ignore the download manifest and re-download all selected sites even if they were previously completed."
			  )
		  )
		),
		
		# -------------------------------------------------------
		# Input requirements instructions
		# -------------------------------------------------------
		tags$details(
		  tags$summary("📥 Input Requirements"),
		  tags$ul(
			tags$li("Latitude/Longitude must be decimal degrees"),
			tags$li("CSV must contain latitude ('lat' or 'latitude') and longitude ('lon', 'longitude' or 'long') columns"),
			tags$li("Shapefiles must include .shp, .shx, .dbf (zipped)"),
			tags$li("Site names are read from 'id', 'site_name', 'site' or 'name' (in that order, not case-sensitive). Sites without a name are auto-generated (e.g. site_1, site_2)"),
			tags$li("Optional 'site_year', 'sowing_date' and 'harvest_date' columns are copied to the summary CSV")
		  )
		),

		# -------------------------------------------------------
		# Output description
		# -------------------------------------------------------
		tags$details(
		  tags$summary("📦 Outputs"),
		  tags$ul(
			tags$li("Weather files are saved in a structured folder system based on format and data type"),
			tags$ul(
			  tags$li("Standard = ASCII (.txt)"),
			  tags$li("APSIM = (.sim) Note: SILO does not include an elevation")
			),
			tags$li("Summary CSV including site (id), station, distance, file paths and request URLs"),
			tags$ul(
			  tags$li("One row per site, format and date range. Later runs update the row, so patch and grid files from separate runs are listed together"),
			  tags$li("Close the file (e.g. in Excel) before clicking Run")
			),
			tags$li("GeoPackage (.gpkg) including:"),

			tags$ul(
			  tags$li("Input points"),
			  tags$li("Result sites (Grid points)"),
			  tags$li("Stations (Patched point stations)"),
			  tags$li("Site-to-station links"),
			  tags$li("State boundaries")
			)
		  )
		),

		# -------------------------------------------------------
		# Folder structure explanation
		# -------------------------------------------------------
		tags$details(
		  tags$summary("📁 Output Folder Structure"),

		  tags$p(strong("Files are organised automatically as follows:")),

		  tags$pre("
	output_directory/
	├── standard/
	│   ├── patch/
	│   │   └── SiteName_Year__StationName_StationID.txt
	│   └── grid/
	│       └── SiteName_Year_site.txt
	│
	└── apsim/
		├── patch/
		│   └── SiteName_Year__StationName_StationID.sim
		└── grid/
			└── SiteName_Year_site.sim
	"),

		  tags$ul(
			tags$li("Patch files are named using the site name, then the nearest station name and number"),
			tags$li("Grid files are named using the site name"),
			tags$li("Year is added when a site_year column is provided"),
			tags$li("Repeated names are numbered in input order (e.g. Tamworth_2014_1, Tamworth_2014_2)"),
			tags$li("Both Patch and Grid files are saved when 'Both' is selected"),
			tags$li("Existing folders are reused if they already exist")
		  )
		),

		# -------------------------------------------------------
		# GIS usage instructions
		# -------------------------------------------------------
		tags$details(
		  tags$summary("🗺️ Using GeoPackage in GIS"),
		  tags$p(strong("QGIS")),
		  tags$ul(
			tags$li("Layer → Add Vector Layer"),
			tags$li("Select .gpkg file"),
			tags$li("Click Add")
		  ),
		  tags$p(strong("ArcGIS Pro")),
		  tags$ul(
			tags$li("Map → Add Data"),
			tags$li("Select .gpkg file"),
			tags$li("Add desired layers")
		  )
		),

		# -------------------------------------------------------
		# QA behaviour explanation
		# -------------------------------------------------------
		tags$details(
		  tags$summary("🔍 QA & Map Behaviour"),
		  tags$ul(
			tags$li("Hover: view site or station info instantly"),
			tags$li("Click site: zoom to site and its nearest station"),
			tags$li("Click station: zoom to all linked sites"),
			tags$li("Click line: view QA details and request URLs"),
			tags$li("Colour-coded lines show distance quality"),
			tags$li("Map auto-zooms after processing"),
			tags$li(
			  strong("Interrupted downloads: "),
			  "If processing is interrupted, completed sites are recorded in the download manifest. Rerunning the download with the same settings automatically resumes progress by skipping previously completed sites."
			),
			#tags$li("Stop cancels processing after current request"),
			tags$li("Layer control allows toggling of grid data, stations and link lines")
		  )
		),

		# -------------------------------------------------------
		# Distance legend (dynamic)
		# -------------------------------------------------------
		tags$details(
		  tags$summary("🎯 Distance to Nearest Station"),
		  tags$ul(    
			tags$p("Distance colouring applies to site-to-station link lines, not the point locations."),
			uiOutput("distance_guide_ui")
		  )
		)
	  )
	),
		
	   br(),
	   
	   
	# -------------------------------------------------------
	# Informational footer
	# - Explains SILO data source and licensing
	# -------------------------------------------------------
	   tags$div(
        style = "font-size: 13px; color: #444; line-height: 1.4;",
    
        tags$p(
          "The SILO Weather Downloader retrieves 'Standard' (ASCII .txt) and APSIM (.sim) formatted Patched point station data and Grid point location data from the Scientific Information for Land Owners (SILO) database.",
          tags$a(
            href = "https://www.longpaddock.qld.gov.au/silo/",
            target = "_blank",
            "https://www.longpaddock.qld.gov.au/silo/"
          ),
        ),

		tags$p(
          "SILO is a database of Australian climate data from 1889 to the present. It provides daily meteorological datasets for a range of climate variables in ready-to-use formats suitable for biophysical modelling, research and climate applications."
        ),

        tags$strong("License:"),

        
		tags$p(
		  "SILO products are freely available under the ",
		  tags$a(
		    href = "https://creativecommons.org/licenses/by/4.0/",
		    target = "_blank",
		    "Creative Commons Attribution 4.0 International (CC BY 4.0)"
		  ),
		  " licence. Under this licence users can copy, modify and redistribute the data, provided you acknowledge SILO as the data source and indicate if any changes were made to the data."
		),
		
		# AAGI SP logo block footer
		tags$div(
		  style = "margin-top:15px; text-align:left;",

			tags$img(
			  src = "AAGI_SPlogo.png",
			  style = "
				width:750px;
				height:auto;
				max-width:100%;
				object-fit:contain;
			  "
			)
		)		

	   ),
  
	  )
    )
  )

# -------------------------------------------------------
# Colourblind helper (Cb safe + toggleable)
# -------------------------------------------------------
	get_link_color <- function(dist, cb_mode = FALSE) {

	  if (isTRUE(cb_mode)) {
		# Colourblind-safe palette (Okabe-Ito)
		ifelse(dist < 5,  "#0072B2",   # blue
		ifelse(dist < 10, "#E69F00",   # orange
							  "#CC79A7"))  # purple
	  } else {
		# Original colours (unchanged)
		ifelse(dist < 5,  "green",
		ifelse(dist < 10, "orange",
							  "red"))
	  }
	}

# -------------------------------------------------------
# Server block
# -------------------------------------------------------

server <- function(input, output, session) {

	# -------------------------------------------------------
	# Load Australia state boundaries (spatial layer)
	# - Uses rnaturalearth to retrieve administrative regions
	# - Returns as an 'sf' object for GIS operations
	# - Wrapped in tryCatch to prevent app crash if it fails
	# -------------------------------------------------------
	aus_states <- tryCatch(
	  rnaturalearth::ne_states(
		country = "Australia",
		returnclass = "sf"
	  ),
	  error = function(e) {
		showNotification("Failed to load state boundaries", type = "error")
		NULL
	  }
	)

	# -------------------------------------------------------
	# Filter dataset to include only primary states/territories
	# - Removes minor or irrelevant administrative regions
	# -------------------------------------------------------
	keep_states <- c(
	  "Queensland",
	  "New South Wales",
	  "Victoria",
	  "Tasmania",
	  "South Australia",
	  "Western Australia",
	  "Northern Territory",
	  "Australian Capital Territory"
	)
	
	aus_states <- aus_states[aus_states$name %in% keep_states, ]
	
	# ------------------------------------------------------- 
    # Add state abbreviations
    # - Used for map labels (e.g. QLD, NSW)
	# -------------------------------------------------------
	aus_states$abbr <- dplyr::recode(aus_states$name,
	  "Queensland" = "QLD",
	  "New South Wales" = "NSW",
	  "Victoria" = "VIC",
	  "Tasmania" = "TAS",
	  "South Australia" = "SA",
	  "Western Australia" = "WA",
	  "Northern Territory" = "NT",
	  "Australian Capital Territory" = "ACT"
	)

	# -------------------------------------------------------
	# Compute centroids of each state polygon
	# - Used to place state labels on the map
	# - st_point_on_surface ensures label point lies within polygon
	# -------------------------------------------------------
	state_centroids <- suppressWarnings(sf::st_point_on_surface(aus_states))

	# Extract numeric coordinates from sf geometry
	coords <- sf::st_coordinates(state_centroids)

	# Store coordinates for Leaflet rendering
	state_centroids$lon <- coords[,1]
	state_centroids$lat <- coords[,2]
	
	# -------------------------------------------------------
	# Reactive storage (application state)
	# - Holds user data, spatial objects, and results
	# - Automatically updates UI when values change
	# -------------------------------------------------------
	rv <- reactiveValues(
	  pts_manual = NULL,
	  pts_file = NULL,
	  centroids = NULL,
	  polys = NULL,
	  result = NULL,
	  #stop = FALSE
	)

	# -------------------------------------------------------
	# Dynamic legend UI (map legend)
	# - Updates automatically based on colourblind mode toggle
	# - Displays distance categories for site-to-station links
	# ------------------------------------------------------
	output$legend_ui <- renderUI({
	
	  # Determine whether colourblind mode is active
	  cb <- if (is.null(input$cb_mode)) FALSE else isTRUE(input$cb_mode)
	  
	  # Helper function to draw coloured circle icons
	  circle <- function(col) {
		tags$span(
		  style = paste0(
			"display:inline-block;
			 width:10px;
			 height:10px;
			 border-radius:50%;
			 background-color:", col, ";
			 margin-right:6px;"
		  )
		)
	  }
	  
	  # Return legend UI with appropriate colour scheme
	  if (cb) {
		tagList(
		  tags$b("Distance (site → station links)"),
		  tags$div(circle("#0072B2"), "Link < 5 km (Good)"),
		  tags$div(circle("#E69F00"), "Link 5–10 km (Moderate)"),
		  tags$div(circle("#CC79A7"), "Link > 10 km (Large)")
		)
	  } else {
		tagList(
		  tags$b("Distance (site → station links)"),
		  tags$div(circle("green"), "Link < 5 km (Good)"),
		  tags$div(circle("orange"), "Link 5–10 km (Moderate)"),
		  tags$div(circle("red"), "Link > 10 km (Large)")
		)
	  }

	})
	
	# Ensure legend remains active even when hidden
	outputOptions(output, "legend_ui", suspendWhenHidden = FALSE)
	
	# -------------------------------------------------------
	# Distance guide UI (used in User Guide panel)
	# - More descriptive legend explaining QA interpretation
	# -------------------------------------------------------	
	output$distance_guide_ui <- renderUI({
	
	  cb <- if (is.null(input$cb_mode)) FALSE else isTRUE(input$cb_mode)

	  circle <- function(col) {
		tags$span(
		  style = paste0(
			"display:inline-block;
			 width:10px;
			 height:10px;
			 border-radius:50%;
			 background-color:", col, ";
			 margin-right:6px;"
		  )
		)
	  }
	  

	  if (isTRUE(input$cb_mode)) {

		tagList(
		  tags$li(tagList(circle("#0072B2"), "Link < 5 km (Good - but always check site vs station elevations)")),
		  tags$li(tagList(circle("#E69F00"), "Link 5–10 km (Moderate)")),
		  tags$li(tagList(circle("#CC79A7"), "Link > 10 km (Large)"))
		)

	  } else {

		tagList(
		  tags$li(tagList(circle("green"), "Link < 5 km (Good - but always check site vs station elevations)")),
		  tags$li(tagList(circle("orange"), "Link 5–10 km (Moderate)")),
		  tags$li(tagList(circle("red"), "Link > 10 km (Large)"))
		)

	  }
	})

	# -------------------------------------------------------
	# Leaflet map rendering (initial state)
	# - Defines base maps, overlays, and map bounds
	# -------------------------------------------------------
	output$map <- renderLeaflet({
	  leaflet() %>%

		# ---------------------------------------------------
		# Base map layers (user can switch between them)
		# ---------------------------------------------------
		addProviderTiles(providers$Esri.WorldImagery, group = "Esri World Imagery") %>%
		addProviderTiles(providers$OpenStreetMap, group = "Open Street Map") %>%
		addProviderTiles(providers$OpenTopoMap, group = "Open Topo Map") %>%
		addProviderTiles(providers$Esri.WorldTopoMap, group = "Esri World Topo Map") %>%
		addProviderTiles(providers$Esri.NatGeoWorldMap, group = "Esri Nat. Geo. Map") %>%

		# Add state boundaries
		addPolygons(
		  data = aus_states,
		  color = "black",
		  weight = 1.2,
		  fill = FALSE,
		  opacity = 0.9,
		  group = "State boundaries",
		  label = ~name
		) %>%
		
		# State label layer
		addLabelOnlyMarkers(
		  data = state_centroids,
		  lng = ~lon,
		  lat = ~lat,
		  label = ~abbr,
		  labelOptions = labelOptions(
			noHide = TRUE,
			direction = "center",
			textOnly = TRUE,
			style = list(
			  "font-size" = "12px",
			  "font-weight" = "bold",
			  "color" = "black"
			)
		  ),
		  group = "State labels"
		) %>%

	# ---------------------------------------------------
	# Layer control panel
	# - Allows toggling base maps and overlays
	# ---------------------------------------------------
	addLayersControl(
	  baseGroups = c("Esri World Imagery", "Open Street Map", "Open Topo Map", "Esri World Topo Map", "Esri Nat. Geo. Map"),

	  overlayGroups = c(
		"State boundaries",
		"State labels",
		"Grid point for site",
		"Patched point station",
		"Site → Station links"
	  ),

	  options = layersControlOptions(collapsed = FALSE)
	) %>%

	  # Set default view extent (Australia)
	  fitBounds(112, -44, 154, -10) %>%

	  # Collapsible Layer Guide
	  htmlwidgets::onRender(LAYER_GUIDE_JS)
	})

	# ---------------------------------------------------
	# Sidebar panel event - allows user to add manual points
	# - Triggered when user clicks "Add Point")
	# ---------------------------------------------------
  observeEvent(input$add,{
 	# Do manual input validation

	# Site name exists
	if (is.null(input$id) || nchar(trimws(input$id)) == 0) {
	  showNotification("Site name is required", type = "error")
	  return(NULL)
	}

	# Latitude - exists and within valid range
	if (is.null(input$lat) || is.na(input$lat)) {
	  showNotification("Latitude is required", type = "error")
	  return(NULL)
	}

	if (input$lat < -90 || input$lat > 90) {
	  showNotification("Latitude must be between -90 and 90", type = "error")
	  return(NULL)
	}

	# Longitude - exists and within valid range
	if (is.null(input$lon) || is.na(input$lon)) {
	  showNotification("Longitude is required", type = "error")
	  return(NULL)
	}

	if (input$lon < -180 || input$lon > 180) {
	  showNotification("Longitude must be between -180 and 180", type = "error")
	  return(NULL)
	}  
	
	# ---------------------------------------------------
	# Create a data frame for the new point
	# ---------------------------------------------------
	df <- data.frame(
      id = input$id,          # site name
      lat = input$lat,        # latitude
      lon = input$lon,        # longitude
      source = "manual",      # identifies origin (manual input)
      order = Sys.time()      # timestamp (used for ordering/undo)
	)

	# ---------------------------------------------------
	# Convert to spatial object (sf)
	# - Required for mapping and spatial operations
	# ---------------------------------------------------
    sfobj <- st_as_sf(df, coords=c("lon","lat"), crs=4326, remove=FALSE)
	
	# Add new point to reactive storage
	rv$pts_manual <- dplyr::bind_rows(rv$pts_manual, sfobj)

	# Remove duplicate points (same id + coordinates).
	rv$pts_manual <- rv$pts_manual %>%
	  dplyr::distinct(id, lat, lon, .keep_all = TRUE)

  })

# ---------------------------------------------------
# Delete / undo controls
# ---------------------------------------------------

	# ---------------------------------------------------
	# Undo last manual point
	# - Removes the most recently added point (manual or file)
	# ---------------------------------------------------
	observeEvent(input$undo_point, {

	  # Retrieve stored points
	  pts_manual <- rv$pts_manual
	  pts_file   <- rv$pts_file
	  
	# Combine all non-centroid points into one dataset
	pts <- dplyr::bind_rows(
	  pts_manual,
	  if (!is.null(pts_file)) pts_file[pts_file$source != "polygon_centroid", ]
	)
	
	  # If no points exist, do nothing
	  if (is.null(pts) || nrow(pts) == 0) {
		return(NULL)
	  }

	# ---------------------------------------------------
	# Identify the most recently added point
	# - Uses 'order' timestamp to find latest entry
	# ---------------------------------------------------
	  last_idx <- which.max(pts$order)
	  last_source <- pts$source[last_idx]
	  
	# ---------------------------------------------------
	# Case 1: Last point came from manual input
	# ---------------------------------------------------
	  if (last_source == "manual" && !is.null(pts_manual) && nrow(pts_manual) > 0) {

		idx <- which.max(pts_manual$order)
		rv$pts_manual <- pts_manual[-idx, ] # remove last manual point
		
	# ---------------------------------------------------
	# Case 2: Last point came from file upload
	# ---------------------------------------------------	
	} else if (last_source == "file" && !is.null(pts_file)) {
	
	# Only consider real points (exclude centroids)
	  pts_file_real <- pts_file[pts_file$source != "polygon_centroid", ]

	  if (nrow(pts_file_real) > 0) {
	  
	  # Map back to original row index in full dataset
		idx_global <- which.max(pts_file$order[pts_file$source != "polygon_centroid"])
		real_rows  <- which(pts_file$source != "polygon_centroid")
		row_to_remove <- real_rows[idx_global]

		rv$pts_file <- pts_file[-row_to_remove, ]
	  }
	}

	  # Reset results (forces user to rerun processing)
	  rv$result <- NULL
	  
	  # Clear map points layer
	  leafletProxy("map") %>%
		clearGroup("points")

	  showNotification("Last point removed", type = "message")
	})

	# ---------------------------------------------------
	# Clear all points (manual + file)
	# - Removes all input points but keeps polygon centroids
	# ---------------------------------------------------
	observeEvent(input$clear_points, {
	  rv$pts_manual <- NULL
	  rv$pts_file   <- NULL   # safe now

	  # Note: polygon centroids are intentionally NOT cleared here
	  rv$result <- NULL
	  rv$stations_sf <- NULL
	  rv$lines_sf <- NULL
	  
	  # Clear all related map layers
	  leafletProxy("map") %>%
		clearGroup("points") %>%
		clearGroup("Grid point for site") %>%
		clearGroup("Patched point station") %>%
		clearGroup("Site → Station links")

	  showNotification("All points cleared (centroids preserved)", type = "warning")
	})

	# ---------------------------------------------------
	# Undo last polygon
	# - Removes most recently added polygon and its centroid
	# ---------------------------------------------------
	observeEvent(input$undo_poly, {

	  if (!is.null(rv$polys) && nrow(rv$polys) > 0) {

		# Remove last polygon
		rv$polys <- rv$polys[-nrow(rv$polys), ]
		
		# Remove corresponding centroid (1:1 relationship)
		if (!is.null(rv$centroids) && nrow(rv$centroids) > 0) {
		  rv$centroids <- rv$centroids[-nrow(rv$centroids), ]
		}

		rv$result <- NULL
		
		# Clear polygon + point layer
		leafletProxy("map") %>%
		  clearGroup("polygons") %>%
		  clearGroup("points")

		showNotification("Last polygon removed", type = "message")
	  }
	})

	# ---------------------------------------------------
	# Clear all polygons and centroids
	# ---------------------------------------------------
	observeEvent(input$clear_polys, {

	  rv$polys <- NULL
	  rv$centroids <- NULL

	  rv$result <- NULL
	  rv$stations_sf <- NULL
	  rv$lines_sf <- NULL
	  
	  # Clear polygon-related layer
	  leafletProxy("map") %>%
		clearGroup("polygons") %>%
		clearGroup("centroids")

	  showNotification("All polygons cleared", type = "warning")
	})

	# ---------------------------------------------------
	# File input handler (CSV or zipped shapefile)
	# - Reads spatial data and stores it in reactive values
	# ---------------------------------------------------

	observeEvent(input$file,{

	  ext <- tolower(tools::file_ext(input$file$name))

	# ---------------------------------------------------
	# Case 1: CSV file (point data)
	# ---------------------------------------------------
	  if (ext == "csv") {

		df <- read_csv(input$file$datapath, show_col_types = FALSE)

		# Locate coordinate columns (lat/latitude, lon/longitude/long)
		lat_col <- find_col(df, LAT_ALIASES)
		lon_col <- find_col(df, LON_ALIASES)

		if (is.null(lat_col) || is.null(lon_col)) {
		  showNotification(
			"CSV needs latitude (lat or latitude) and longitude (lon, longitude or long) columns",
			type = "error",
			duration = 10
		  )
		  return(NULL)
		}

		lat <- suppressWarnings(as.numeric(df[[lat_col]]))
		lon <- suppressWarnings(as.numeric(df[[lon_col]]))
		df[[lat_col]] <- NULL
		df[[lon_col]] <- NULL
		df$lat <- lat
		df$lon <- lon

		# Read site names into 'id'
		df <- standardise_sites(df)

		# Drop rows without usable coordinates
		valid <- !is.na(df$lat) & !is.na(df$lon)

		if (any(!valid)) {
		  showNotification(
			paste(sum(!valid), "row(s) skipped: missing or non-numeric coordinates"),
			type = "warning",
			duration = 10
		  )
		  df <- df[valid, ]
		}

		if (nrow(df) == 0) return(NULL)

		# Convert to spatial format
		sfobj <- st_as_sf(df, coords = c("lon","lat"), crs = 4326, remove = FALSE)
		
		# Extract coordinates for mappin
		coords <- st_coordinates(sfobj)
		sfobj$lon <- coords[,1]
		sfobj$lat <- coords[,2]
		
		# Add metadata field
		sfobj$source <- "file"
		sfobj$order <- Sys.time() + runif(nrow(sfobj), 0, 1)
		
		# Store and deduplicate
		rv$pts_file <- drop_duplicate_sites(
		  dplyr::bind_rows(rv$pts_file, sfobj)
		)

	# ---------------------------------------------------
	# Case 2: ZIP file (expected shapefile)
	# ---------------------------------------------------
	  } else if (ext == "zip") {

	# Unzip to temporary directory (prevents conflicts)
	unzip_dir <- tempfile(pattern = "upload_")
	dir.create(unzip_dir)
	unzip(input$file$datapath, exdir = unzip_dir)

	# Check for shapefile 
	shp_files <- list.files(
	  unzip_dir,
	  pattern = "\\.shp$",
	  full.names = TRUE
	)

	if (length(shp_files) == 0) {
	  stop("No .shp file found inside zip archive")
	}

	if (length(shp_files) > 1) {
	  stop("Multiple shapefiles found in zip — please zip only one shapefile")
	}

	shp_path <- shp_files[1]

		# Validate required shapefile components
		required_ext <- c(".shp", ".shx", ".dbf")
		base <- tools::file_path_sans_ext(shp_path)

		missing_files <- required_ext[
		  !file.exists(paste0(base, required_ext))
		]

		if (length(missing_files) > 0) {
		  stop(paste(
			"Invalid shapefile: missing components:",
			paste(missing_files, collapse = ", ")
		  ))
		}

		# Read shapefile
		sfobj <- tryCatch(
		  suppressWarnings(
			st_read(shp_path, quiet = TRUE, options = c("ENCODING=UTF-8"))
		  ),
		  error = function(e) stop("Failed to read shapefile")
		)

		# Ensure CRS is WGS84
		if (!is.na(st_crs(sfobj))) {
		  sfobj <- st_transform(sfobj, 4326)
		}

		# Read site names into 'id'
		sfobj <- standardise_sites(sfobj)

		# Determine geometry type (points vs polygons)
		geom_type <- unique(sf::st_geometry_type(sfobj))

		# ---------------------------------------------------
		# POINT geometries
		# ---------------------------------------------------
		if (all(geom_type %in% c("POINT", "MULTIPOINT"))) {

		  coords <- st_coordinates(sfobj)
		  sfobj$lon <- coords[,1]
		  sfobj$lat <- coords[,2]

		  
		  sfobj$source <- "file"
		  sfobj$order <- Sys.time() + runif(nrow(sfobj), 0, 1)

		# Store and remove repeated sites
		rv$pts_file <- drop_duplicate_sites(
		  dplyr::bind_rows(rv$pts_file, sfobj)
		)

		# ---------------------------------------------------
		# POLYGON geometries
		# ---------------------------------------------------
		} else if (all(geom_type %in% c("POLYGON", "MULTIPOLYGON"))) {

		#  Store polygons (remove duplicates)
		rv$polys <- dplyr::bind_rows(rv$polys, sfobj)

		rv$polys <- rv$polys %>%
		  dplyr::mutate(geom_key = sf::st_as_text(geometry)) %>%
		  dplyr::distinct(geom_key, .keep_all = TRUE) %>%
		  dplyr::select(-geom_key)


		  # Create centroids for polygon features
		  sfobj <- sf::st_make_valid(sfobj)	  

		  cent <- suppressWarnings(sf::st_point_on_surface(sfobj))
		  coords <- st_coordinates(cent)
		  cent$lon <- coords[,1]
		  cent$lat <- coords[,2]		  
		  
		# Tag as centroid data
		cent$source <- "polygon_centroid"

		# Unique ID for deduplication
		cent$centroid_id <- paste0(
		  round(cent$lon, 6), "_",
		  round(cent$lat, 6)
		)

		cent$order <- Sys.time() + runif(nrow(cent), 0, 1)

	# Store centroids (avoid duplicates)
	rv$centroids <- if (is.null(rv$centroids)) {

	  cent

	} else {

	  # prevent duplicates
	  if (!"centroid_id" %in% names(rv$centroids)) {
		rv$centroids$centroid_id <- NA_character_
	  }

	  new_cent <- cent[!(cent$centroid_id %in% rv$centroids$centroid_id), ]

	  if (nrow(new_cent) > 0) {
		dplyr::bind_rows(rv$centroids, new_cent)
	  } else {
		rv$centroids
	  }
	}
	
	rv$centroids <- rv$centroids %>%
	  dplyr::distinct(centroid_id, .keep_all = TRUE)


		}

	  }

	})

  # Stop observer - inform user that cancellation is in progress (currently does not work)
	#observeEvent(input$stop,{
	  #rv$stop <- TRUE
	  #showNotification(
		#"Stop requested. Finishing current site...",
		#type = "warning",
		#duration = 5
	  #)
	#})

	# ---------------------------------------------------
	# MASTER map redraw observer
	# - Automatically updates map whenever inputs change
	# - Handles ALL input geometries (points + polygons + centroids)
	# ---------------------------------------------------
	observe({

	  proxy <- leafletProxy("map")

	# Always clear dynamic layers before redraw
	proxy %>%
	  clearGroup("centroids") %>%
	  clearGroup("polygons")

	  # # If no data exists, stop here (map cleared)
	  if (is.null(rv$pts_manual) && is.null(rv$pts_file) && is.null(rv$polys)) {
		return(NULL)
	  }


	# ---------------------------------------------------
	# Combine input points (manual + file)
	# ---------------------------------------------------
	pts_combined <- dplyr::bind_rows(
	  rv$pts_manual,
	  rv$pts_file
	)

	# Keep centroids separate
	centroids <- rv$centroids
	
	  m <- leafletProxy("map")

	# ---------------------------------------------------
	# Draw polygons (if present)
	# ---------------------------------------------------
	  if (!is.null(rv$polys) && nrow(rv$polys) > 0) {
		m <- m %>%
		addPolygons(
		  data = rv$polys,
		  color = if (isTRUE(input$cb_mode)) "#0072B2" else "blue",
		  weight = 2,
		  fillOpacity = 0.2,
		  group = "polygons"
		)
	  }

	# ---------------------------------------------------
	# Draw lines (only if geometry is LINESTRING)
	# - Defensive check prevents crashes on bad geometry
	# ---------------------------------------------------
	  # ---- Lines (SAFE geometry check)
	  if (!is.null(pts_combined) && inherits(pts_combined, "sf") && nrow(pts_combined) > 0) {

		gtypes <- sf::st_geometry_type(pts_combined)

		if (any(gtypes %in% c("LINESTRING","MULTILINESTRING"))) {
		  m <- m %>%
			addPolylines(
			  data = pts_combined,
			  color = if (isTRUE(input$cb_mode)) "#0072B2" else "blue",
			  weight = 2,
			  group = "lines"
			)
		}
	  }

	# ---------------------------------------------------
	# Draw input points (manual + file)
	# - Includes strong safety checks
	# ---------------------------------------------------
	if (!is.null(pts_combined) &&
		inherits(pts_combined, "sf") &&
		nrow(pts_combined) > 0 &&
		all(c("lon", "lat") %in% names(pts_combined))) {

	  # Remove points with missing coordinates
	  pts_draw <- pts_combined[!is.na(pts_combined$lon) & !is.na(pts_combined$lat), ]

	  if (nrow(pts_draw) > 0) {

		m <- m %>%
		  addCircleMarkers(
			data = pts_draw,
			lng = ~lon,
			lat = ~lat,
			radius = 5,
			color = if (isTRUE(input$cb_mode)) "#D55E00" else "red",
			fillColor = if (isTRUE(input$cb_mode)) "#D55E00" else "red",
			fillOpacity = 0.9,
			group = "points"
		  )
	  }
	}

	# ---------------------------------------------------
	# Draw polygon centroids (separate from points)
	# ---------------------------------------------------	
	if (!is.null(rv$centroids) &&
		inherits(rv$centroids, "sf") &&
		nrow(rv$centroids) > 0 &&
		all(c("lon", "lat") %in% names(rv$centroids))) {

	  m <- m %>%
		addCircleMarkers(
		  data = rv$centroids,
		  lng = ~lon,
		  lat = ~lat,
		  radius = 5,
		  color = if (isTRUE(input$cb_mode)) "#D55E00" else "red",
		  fillColor = if (isTRUE(input$cb_mode)) "#D55E00" else "red",
		  fillOpacity = 0.9,
		  group = "centroids"
		)
	}

	})

	# ---------------------------------------------------
	# Browse button: choose the output directory
	# - Opens the system "Select folder" window on this computer
	# - The chosen folder is written into the Output directory box
	# ---------------------------------------------------
	browse_closed <- 0

	observeEvent(input$outdir_browse, {

	  # Ignore clicks made while the window was open (they arrive after it closes)
	  if (as.numeric(Sys.time()) - browse_closed < 1) return(NULL)

	  # The window opens on the computer running R, so the browser must be on it too
	  host <- session$clientData$url_hostname
	  on_this_computer <- is.null(host) ||
		host %in% c("localhost", "127.0.0.1", "::1", "[::1]")

	  chosen <- tryCatch({
		if (!on_this_computer) stop("The app is running on another computer")
		choose_folder(start_folder(input$outdir))
	  }, error = function(e) {
		showNotification(
		  "The folder window could not be opened. Paste the folder path into the box instead",
		  type = "warning",
		  duration = 8
		)
		NULL
	  })

	  browse_closed <<- as.numeric(Sys.time())

	  if (!is.null(chosen)) {
		updateTextInput(session, "outdir", value = native_path(chosen))
	  }
	})

	# ---------------------------------------------------
	# Open output folder button
	# - Opens directory in OS file explorer
	# - Works across Windows, Mac, Linux
	# ---------------------------------------------------
	observeEvent(input$open_folder, {

	  req(input$outdir)

	  path <- clean_path(input$outdir)

	  # Validate directory exists
	  if (!dir.exists(path)) {
		showNotification("Directory does not exist", type = "error")
		return(NULL)
	  }

	  path <- native_path(path)

	  # Cross-platform handling
	  if (.Platform$OS.type == "windows") {
		shell.exec(path)
	  } else if (Sys.info()[["sysname"]] == "Darwin") {
		system2("open", shQuote(path))
	  } else {
		system2("xdg-open", shQuote(path))
	  }

	})

	# ---------------------------------------------------
	# MAIN processing trigger
	# - Runs when user clicks "Run"
	# - Validates all inputs before starting downloads
	# ---------------------------------------------------
    observeEvent(input$run,{
	
	# Get system start time for run
	run_start_time <- Sys.time()
	
	# User notification showing force reprocessing is enabled
	if (isTRUE(input$ignore_manifest)) {

	  showNotification(
		"Force reprocess enabled: all matching sites will be downloaded again",
		type = "warning",
		duration = 5
	  )

	}
	
	# Combine all spatial inputs
	pts <- bind_rows(
	  rv$pts_manual,
	  rv$pts_file,
	  rv$centroids
	)
	

	# ---------------------------------------------------
	# Validation checks BEFORE processing
	# Prevents API calls, crashes, or invalid outputs
	# ---------------------------------------------------

	if (is.null(pts) || nrow(pts) == 0) {
	  showNotification("Add a point or upload a file before clicking Run", type = "error")
	  return(NULL)
	}

	# Output directory validation
	outdir <- clean_path(input$outdir)

	if (length(outdir) == 0 || !nzchar(outdir) ||
		tolower(outdir) == "output path") {

	  showNotification("Please provide a valid output directory path", type = "error")
	  return(NULL)
	}
	
	# The folder itself, or its parent, must already exist
	if (!dir.exists(outdir) && !dir.exists(dirname(outdir))) {
	  showNotification("The specified path does not exist", type = "error")
	  return(NULL)
	}
	
	# Email validation and format check
	email_val <- input$email

	if (is.null(email_val) || nchar(trimws(email_val)) == 0) {
	  showNotification("Email is required", type = "error")
	  return(NULL)
	}
	
	if (!grepl("@", input$email)) {
	  showNotification("Please enter a valid email address", type = "error")
	  return(NULL)
	}

	# Start and end date validations
	if (is.null(input$start) || length(input$start) == 0 || is.na(input$start)) {
	  showNotification("Start date is required", type = "error")
	  return(NULL)
	}

	if (is.null(input$end) || length(input$end) == 0 || is.na(input$end)) {
	  showNotification("End date is required", type = "error")
	  return(NULL)
	}

	if (input$start > input$end) {
	  showNotification("Start date must be before end date", type = "error")
	  return(NULL)
	}


	# Coordinate validation
	if (any(is.na(pts$lat)) || any(is.na(pts$lon))) {
	  showNotification("Invalid coordinates detected", type = "error")
	  return(NULL)
	}

	if (any(pts$lat < -90 | pts$lat > 90)) {
	  showNotification("Latitude must be between -90 and 90", type = "error")
	  return(NULL)
	}

	if (any(pts$lon < -180 | pts$lon > 180)) {
	  showNotification("Longitude must be between -180 and 180", type = "error")
	  return(NULL)
	}	

	# ---------------------------------------------------
	# Initialise processing state
	# ---------------------------------------------------
    #rv$stop <- FALSE
	
	# Resume from fail or exit
	manifest_file <- file.path(
	  outdir,
	  "silo_download_manifest.csv"
	)

	if (file.exists(manifest_file)) {

	  manifest <- tryCatch(
		read.csv(
		  manifest_file,
		  stringsAsFactors = FALSE
		),
		error = function(e) NULL
	  )
	  
	if (!is.null(manifest)) {

	  if (!"timestamp" %in% names(manifest)) {
		manifest$timestamp <- NA_character_
	  }

	  if (!"elapsed_sec" %in% names(manifest)) {
		manifest$elapsed_sec <- NA_real_
	  }

	  # Older manifests have no coordinates, so their sites are downloaded again
	  if (!"lat" %in% names(manifest)) {
		manifest$lat <- NA_real_
	  }

	  if (!"lon" %in% names(manifest)) {
		manifest$lon <- NA_real_
	  }

	}

	} else {

	  manifest <- data.frame(
		site_id = character(),
		start_date = character(),
		end_date = character(),
		format = character(),
		datatype = character(),
		status = character(),
		timestamp = character(),
		elapsed_sec = numeric(),
		lat = numeric(),
		lon = numeric(),
		stringsAsFactors = FALSE
	  )

	}
	
	# clean duplicates from the manifest
	if (!is.null(manifest) && nrow(manifest) > 0) {

	if (!"elapsed_sec" %in% names(manifest)) {
	  manifest$elapsed_sec <- NA_real_  
	 }
  
	  manifest <- manifest[
		!duplicated(
		  paste(
			manifest$site_id,
			manifest$start_date,
			manifest$end_date,
			manifest$format,
			manifest$datatype,
			manifest$status,
			manifest$lat,
			manifest$lon
		  )
		),
	  ]

	}

	# Resume helper functions
	# A site matches on its file key AND location, plus the current settings
	site_completed <- function(site_id, site_lat, site_lon) {

	  if (is.null(manifest) || nrow(manifest) == 0) {
		return(FALSE)
	  }

	  # which() ignores NA comparisons (e.g. entries without coordinates)
	  length(which(
		manifest$site_id == site_id &
		abs(manifest$lat - site_lat) < 1e-6 &
		abs(manifest$lon - site_lon) < 1e-6 &
		manifest$start_date == as.character(input$start) &
		manifest$end_date == as.character(input$end) &
		manifest$format == input$format &
		manifest$datatype == input$datatype &
		manifest$status == "completed"
	  )) > 0
	}


	mark_completed <- function(site_id, site_lat, site_lon) {

	  manifest <<- rbind(
		manifest,
		data.frame(
		  site_id = site_id,
		  start_date = as.character(input$start),
		  end_date = as.character(input$end),
		  format = input$format,
		  datatype = input$datatype,
		  status = "completed",
		  timestamp = format(
		    Sys.time(),
		    "%Y-%m-%d %H:%M:%S"
		  ),
		  elapsed_sec = round(
		    as.numeric(
			  difftime(
			    Sys.time(),
			    run_start_time,
			    units = "secs"
			  )
		    ),
		    1
		  ),
		  lat = unname(site_lat),
		  lon = unname(site_lon),
		  stringsAsFactors = FALSE
		)
	  )

	  write.csv(
		manifest,
		manifest_file,
		row.names = FALSE
	  )
	}
	
	# Create output directories
	dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

	# Top-level directories
	standard_dir <- file.path(outdir, "standard")
	apsim_dir <- file.path(outdir, "apsim")

	dir.create(standard_dir, showWarnings = FALSE)
	dir.create(apsim_dir, showWarnings = FALSE)

	# Subdirectories (patch + grid)
	dirs <- list(
	  standard_patch = file.path(standard_dir, "patch"),
	  standard_drill = file.path(standard_dir, "grid"),
	  apsim_patch = file.path(apsim_dir, "patch"),
	  apsim_drill = file.path(apsim_dir, "grid")
	)
	
	# Create required output directories and subdirectories at output location
	lapply(dirs, function(d) dir.create(d, showWarnings = FALSE))

	# ---------------------------------------------------
	# Fetch SILO station metadata
	# - Retrieves list of stations used for nearest-neighbour matching
	# ---------------------------------------------------
	stations <- fetch_stations()

	# Combine all input spatial points
	pts <- bind_rows(
	  rv$pts_manual,
	  rv$pts_file,
	  rv$centroids
	)

	# ---------------------------------------------------
	# Ensure coordinate systems match
	# - Transforms user inputs to same CRS as state boundaries
	# ---------------------------------------------------
	pts <- sf::st_transform(pts, sf::st_crs(aus_states))

	# ---------------------------------------------------
	# Ensure every site has a valid ID
	# - Site names are read at upload (see standardise_sites)
	# - Sites without a name are auto-generated as site_X
	# - Must run before the state join, which has its own name fields
	# ---------------------------------------------------
	missing_idx <- which(is.na(pts$id) | pts$id == "")
	pts$id[missing_idx] <- paste0("site_", missing_idx)

	# Unique, file-safe key per site (used for file names and resume)
	pts$file_key <- make_file_keys(pts$id, pts[["site_year"]])

	# Spatial join (assign state to each point)
	# Adds state name and abbreviation from polygon layer
	pts$state_name <- NULL
	pts$state_abbr <- NULL

	pts_with_state <- sf::st_join(
	  pts,
	  dplyr::transmute(aus_states, state_name = name, state_abbr = abbr),
	  left = TRUE
	)

	# A point on a state border can match twice: keep one row per site
	pts_with_state <- pts_with_state[!duplicated(pts_with_state$file_key), ]

	# Helper: safely extract values (handles NULL/list edge cases)
	safe_val <- function(x) {
	  if (is.null(x) || length(x) == 0) return(NA_character_)
	  if (is.list(x)) x <- unlist(x)
	  as.character(x)[1]
	}

	# ---------------------------------------------------
	# Core processing function (per site)
	# - Matches nearest station
	# - Downloads SILO data
	# - Writes output files
	# ---------------------------------------------------
    process_site <- function(i){

	site <- pts_with_state[i,]
	
	# Extract coordinates
	coords <- sf::st_coordinates(site)

	# Validate geometry (skip invalid points)
	if (nrow(coords) == 0 || any(is.na(coords[1,]))) {
	  cat(
		paste(Sys.time(), "INVALID GEOMETRY:", site$id, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )
	  return(NULL)
	}

	site_lon <- coords[1, 1]
	site_lat <- coords[1, 2]
	site_id  <- as.character(site$id)[1]
	
	# Find nearest SILO station - uses distance function
	d <- dist_km(site_lat, site_lon,
				 stations$Latitude,
				 stations$Longitude)
	
	# Skip site if all distances invalid
	if (all(is.na(d))) {

	  cat(
		paste(Sys.time(), "SKIPPED SITE (ALL DIST NA):", site_id, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  return(NULL)
	}

	idx <- which.min(d)
	
	# Skip site if no valid nearest station	
	if (length(idx) == 0 || is.na(idx)) {

	  cat(
		paste(Sys.time(), "NO NEAREST STATION:", site_id, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  return(NULL)
	}

	# Extract station metadata
	nearest <- stations[idx, ]
    station_name <- clean_name(nearest$StationName)
	station_id <- nearest$StationID
	station_lat <- as.numeric(nearest$Latitude)
	station_lon <- as.numeric(nearest$Longitude)
	station_state <- as.character(nearest$State)
	station_elevation <- as.numeric(nearest$Elevation)
	
	# Determine SILO output format and file type
    file_ext <- ifelse(input$format=="apsim",".sim",".txt")

	# Select correct output folder (standard vs apsim)
	format_dir <- if (input$format == "apsim") apsim_dir else standard_dir

	patch_dir <- file.path(format_dir, "patch")
	drill_dir <- file.path(format_dir, "grid")

      
	# Allow safe cancellation before API call
	#if (rv$stop) return(NULL)
	
	# ---------------------------------------------------
	# Build API request URLs (used for QA/debugging)
	# ---------------------------------------------------
	patch_url_str <- NA
	drill_url_str <- NA

	if (input$datatype %in% c("patch", "both")) {
	  patch_url_str <- paste0(
		PATCH_URL,
		"?format=", input$format,
		"&station=", nearest$StationID,
		"&start=", format(input$start,"%Y%m%d"),
		"&finish=", format(input$end,"%Y%m%d"),
		"&username=", input$email
	  )
	}

	if (input$datatype %in% c("drill", "both")) {
	  drill_url_str <- paste0(
		DRILL_URL,
		"?format=", input$format,
		"&lat=", round(site_lat,4),
		"&lon=", round(site_lon,4),
		"&start=", format(input$start,"%Y%m%d"),
		"&finish=", format(input$end,"%Y%m%d"),
		"&username=", input$email
	  )
	}

	# ---------------------------------------------------
	# Download one SILO file and write it to disk
	# - Returns the file text, or NULL if the request or write failed
	# ---------------------------------------------------
	fetch_file <- function(url, query, file_path, label) {

	  log_error <- function(msg) {
		cat(
		  paste(Sys.time(), msg, "\n"),
		  file = file.path(outdir, "error_log.txt"),
		  append = TRUE
		)
	  }

	  r <- tryCatch(
		RETRY(
		  "GET",
		  url,
		  query = query,
		  timeout(30),
		  times = 3,
		  pause_base = 1
		),
		error = function(e) NULL
	  )

	  txt <- if (is.null(r) || http_error(r)) NULL else
		tryCatch(content(r, "text"), error = function(e) NULL)

	  # Handle failed or empty response
	  if (is.null(txt) || is.na(txt) || !nzchar(txt)) {
		log_error(paste(
		  label, "FAILED:", site_id,
		  if (!is.null(r)) paste("| HTTP status", status_code(r))
		))
		return(NULL)
	  }

	  # Write output file
	  written <- tryCatch({
		writeLines(txt, file_path)
		TRUE
	  }, error = function(e) {
		log_error(paste("WRITE FAILED:", file_path))
		FALSE
	  })

	  if (!written) return(NULL)

	  txt
	}

	# File paths stay NA unless the file is actually written
	patch_file <- NA_character_
	drill_file <- NA_character_
	site_elev_m <- NA_real_

	# ---------------------------------------------------
	# PATCH request (station data)
	# - File name: SiteKey__StationName_StationID
	# ---------------------------------------------------
	if (input$datatype %in% c("patch", "both")) {

	  patch_file_path <- file.path(
		patch_dir,
		paste0(site$file_key, "__", station_name, "_", station_id, file_ext)
	  )

	  patch_txt <- fetch_file(
		PATCH_URL,
		list(
		  format = input$format,
		  station = nearest$StationID,
		  start = format(input$start, "%Y%m%d"),
		  finish = format(input$end, "%Y%m%d"),
		  username = input$email
		),
		patch_file_path,
		"PATCH"
	  )

	  if (!is.null(patch_txt)) patch_file <- patch_file_path
	}

	# ---------------------------------------------------
	# Grid Point request (formerly data drill data)
	# - File name: SiteKey_site
	# ---------------------------------------------------
	  #if (rv$stop) return(NULL)

	if (input$datatype %in% c("drill", "both")) {

	  drill_file_path <- file.path(drill_dir, paste0(site$file_key, "_site", file_ext))

	  drill_txt <- fetch_file(
		DRILL_URL,
		list(
		  format = input$format,
		  lat = round(site_lat, 4),
		  lon = round(site_lon, 4),
		  start = format(input$start, "%Y%m%d"),
		  finish = format(input$end, "%Y%m%d"),
		  username = input$email
		),
		drill_file_path,
		"DRILL"
	  )

	  if (!is.null(drill_txt)) {

		drill_file <- drill_file_path

		# Extract site elevation from drill_txt (grid data)
		lines <- strsplit(drill_txt, "\n")[[1]]

		# Look for elevation line (robust regex)
		elev_line <- grep("elevation|Elevation", lines, value = TRUE)

		if (length(elev_line) > 0) {

		  # Extract numeric value
		  elev_val <- regmatches(
			elev_line[1],
			regexpr("[0-9]+\\.?[0-9]*", elev_line[1])
		  )

		  site_elev_m <- suppressWarnings(as.numeric(elev_val))[1]
		}
	  }
	}

	# Define format
	format_out <- input$format

	# ---------------------------------------------------
	# Build output record (one row per site)
	# - Captures site info, station match, distances
	# - Also stores file paths and API URLs
	# ---------------------------------------------------
	data.frame(
	
	  # Site information
	  id = site_id,
	  site_name = site_id,
	  file_key = site$file_key,
	  site_year = safe_val(site[["site_year"]]),
	  sowing_date = safe_val(site[["sowing_date"]]),
	  harvest_date = safe_val(site[["harvest_date"]]),
	  lat = unname(site_lat),
	  lon = unname(site_lon),
	  site_elev_m = site_elev_m,

	  site_state = safe_val(site$state_abbr),
	  site_state_name = safe_val(site$state_name),

	  # Matched station information
	  station = as.character(station_name),
	  station_id = as.character(station_id),
	  station_state = station_state,
	  station_elev_m = station_elevation,

	  # Station coordinates
	  station_lat_dd = round(station_lat, 4),
	  station_lon_dd = round(station_lon, 4),
	  
	  # Distance from site → station
	  dist_km = if (all(is.na(d))) NA_real_ else round(min(d, na.rm = TRUE), 1),
	  
	  # Output file metadata
	  format = format_out,
	  start_date = as.character(input$start),
	  end_date = as.character(input$end),
	  patch_file_path = native_path(patch_file),
	  drill_file_path = native_path(drill_file),
	  
	  # API request tracking (QA/audit)
	  patch_url = patch_url_str,
	  drill_url = drill_url_str,

	  stringsAsFactors = FALSE
	)
  }

	# ---------------------------------------------------
	# Sequential processing loop (C Iterates through all sites 
	# - Updates progress bar
	# - Calls process_site() for each site
	# ---------------------------------------------------
	n <- nrow(pts_with_state)
	n_skipped <- 0
	n_failed <- 0
	n_unsaved <- 0

	withProgress(message = "Processing", value = 0, {

	# Pre-allocate list to store results
	res_list <- vector("list", n)

	for (i in seq_len(n)) {

    # Allow Shiny to process UI events
    later::run_now(timeout = 0)
	Sys.sleep(0.1)
	
	#if (isTRUE(rv$stop)) {
	  #showNotification(
		#paste(
		  #"Processing stopped at site",
		  #i - 1,
		  #"of",
		  #n
		#),
		#type = "warning",
		#duration = 5
	  #)
	  #break
	#}

    # Extract current site - Used for progress + validation (no API call yet)
	site <- pts_with_state[i,]
	
	coords <- sf::st_coordinates(site)
	
	# Skip invalid geometry
	if (nrow(coords) == 0 || any(is.na(coords[1,]))) {
	  next
	}
	site_lon <- coords[1, 1]
	site_lat <- coords[1, 2]
	site_id  <- as.character(site$id)[1]

	# Resume completed downloads unless user forces reprocessing
	if (!isTRUE(input$ignore_manifest) &&
		site_completed(site$file_key, site_lat, site_lon)) {

	  message(
		paste(
		  "Skipping completed site:",
		  site$file_key
		)
	  )

	  n_skipped <- n_skipped + 1
	  next
	}

    # ---------------------------------------------------
    # Find nearest station (quick calculation)
    # - Used for progress display only
    # ---------------------------------------------------
	d <- dist_km(site_lat, site_lon,
				 stations$Latitude,
				 stations$Longitude)

	# Skip if distances invalid
	if (all(is.na(d))) {

	  cat(
		paste(Sys.time(), "SKIPPED SITE (ALL DIST NA):", site_id, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  next
	}

	idx <- which.min(d)

	# Skip if no nearest station found
	if (length(idx) == 0 || is.na(idx)) {

	  cat(
		paste(Sys.time(), "NO NEAREST STATION:", site_id, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  next
	}

	# Extract station info for progress display
	nearest <- stations[idx, ]
	station_name <- clean_name(nearest$StationName)
	station_id <- nearest$StationID
	station_lat <- as.numeric(nearest$Latitude)
	station_lon <- as.numeric(nearest$Longitude)
	station_state <- as.character(nearest$State)
	station_elevation <- as.numeric(nearest$Elevation)
	
	# Update progress bar
	incProgress(
	  1 / n,
	  detail = paste("Downloading: Site", i, "/", n,
					 "| Station: ", station_name)
	)

    # Check for stop BEFORE processing site
    #if (rv$stop) {
      #showNotification(
        #paste("Processing cancelled at site", i - 1, "of", n),
        #type = "warning"
      #)
      #break
    #}

    # ---------------------------------------------------
    # Run core processing function
    # - This performs API calls and file writing
    # ---------------------------------------------------
	res <- tryCatch(
	  process_site(i),
	  error = function(e) {
		cat(
		  paste(Sys.time(), "PROCESS_SITE ERROR:", e$message, "\n"),
		  file = file.path(outdir, "error_log.txt"),
		  append = TRUE
		)
		NULL
	  }
	)
	
	# Log failure (extra safeguard)
	if (inherits(res, "try-error")) {
	cat(
	  paste(Sys.time(), "DRILL FAILED:", site_id, "\n"),
	  file = file.path(outdir, "error_log.txt"),
	  append = TRUE
	)
}

    # ---------------------------------------------------
    # Store valid results
    # - Ensures consistent structure across all sites
    # ---------------------------------------------------
	if (!inherits(res, "try-error") && !is.null(res)) {

	# Define expected output columns
	expected_cols <- c(
	  "id","site_name","file_key",
	  "site_year","sowing_date","harvest_date",
	  "lat","lon", "site_elev_m",
	  "site_state","site_state_name",
	  "station","station_id","station_state","station_elev_m",
	  "station_lat_dd","station_lon_dd",
	  "dist_km","format",
	  "start_date","end_date","datatype",
	  "patch_file_path",
	  "drill_file_path",
	  "patch_url",
	  "drill_url"
	)

	  # Add any missing columns as NA
	  missing <- setdiff(expected_cols, names(res))
	  for (col in missing) res[[col]] <- NA

	  # Reorder columns consistently
	  res <- res[, expected_cols, drop = FALSE]
	  
	  # A site is complete only when every requested file was written in this run
	  # (checked before the summary merge adds files from earlier runs)
	  complete <-
		(input$datatype == "drill" || !is.na(res$patch_file_path)) &&
		(input$datatype == "patch" || !is.na(res$drill_file_path))

	  if (!complete) n_failed <- n_failed + 1

	  # Create or update the live summary file
	  summary_file <- file.path(
	    outdir,
	    "silo_station_summary.csv"
	  )

	  summary_saved <- tryCatch({
		res <- update_summary(res, summary_file)
		TRUE
	  }, error = function(e) {
		cat(
		  paste(Sys.time(), "SUMMARY WRITE ERROR:", e$message, "\n"),
		  file = file.path(outdir, "error_log.txt"),
		  append = TRUE
		)
		FALSE
	  })

	  if (!summary_saved) {
		n_unsaved <- n_unsaved + 1
		res$datatype <- listed_datatype(res)
	  }

	  # Record completed sites in the manifest for resuming downloads
	  # - Only after the summary row is saved, so unsaved sites run again
	  if (complete && summary_saved) {

		tryCatch(

		  mark_completed(site$file_key, site_lat, site_lon),

		  error = function(e) {

			cat(
			  paste(
				Sys.time(),
				"MANIFEST ERROR:",
				e$message,
				"\n"
			  ),
			  file = file.path(
				outdir,
				"error_log.txt"
			  ),
			  append = TRUE
			)

		  }
		)
	  }

	  # Store  in results list
	  res_list[[i]] <- res
	}
  }
})

	# ---------------------------------------------------
	# Clean results list
	# - Remove NULL entries from failed/skipped sites
	# ---------------------------------------------------
	res_list <- res_list[!sapply(res_list, is.null)]
	
	# If no valid results → stop
	if (length(res_list) == 0) {
	  if (n > 0 && n_skipped == n) {
		showNotification(
		  "All sites were already completed. Tick 'Force reprocess existing sites' to download them again",
		  type = "warning",
		  duration = 10
		)
	  } else {
		showNotification("No valid results returned", type = "error")
	  }
	  return(NULL)
	}

	if (n_failed > 0) {
	  showNotification(
		paste(n_failed, "site(s) had failed downloads - see error_log.txt. Run again to retry them"),
		type = "warning",
		duration = 10
	  )
	}

	if (n_unsaved > 0) {
	  showNotification(
		paste(
		  n_unsaved, "site(s) could not be saved to silo_station_summary.csv.",
		  "Close the file (e.g. in Excel) and run again"
		),
		type = "error",
		duration = NULL
	  )
	}

	# Combine all rows into single data frame
	# Safe bind (prevents crash if inconsistent st

	safe_rows <- tryCatch({
	  dplyr::bind_rows(res_list)
	}, error = function(e) {

	  # Log failure
	  cat(
		paste(Sys.time(), "BIND_ROWS FAILED:", e$message, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  return(NULL)
	})
	
	# Store final results in reactive storage
	rv$result <- safe_rows

	# Ensure elevation column always exists (prevents map crashes)
	if (!"site_elev_m" %in% names(rv$result)) {
	  rv$result$site_elev_m <- NA_real_
	}	
	
	if (!is.null(rv$result) && nrow(rv$result) > 0) {
		
	# Zoom map to show all result points
	  leafletProxy("map") %>%
		fitBounds(
		  lng1 = min(rv$result$lon, na.rm = TRUE),
		  lat1 = min(rv$result$lat, na.rm = TRUE),
		  lng2 = max(rv$result$lon, na.rm = TRUE),
		  lat2 = max(rv$result$lat, na.rm = TRUE)
		)

	}
	
	# If only one site → zoom closer	
	if (nrow(rv$result) == 1) {
	  leafletProxy("map") %>%
		setView(
		  lng = rv$result$lon[1],
		  lat = rv$result$lat[1],
		  zoom = 10
		)
	}

	
	# Create station + line layers
	if (!is.null(rv$result) && nrow(rv$result) > 0) {

	  # Stations layer (unique)
	  stations_df <- rv$result %>%
		dplyr::distinct(
		  station_id,
		  station,
		  station_state,
		  station_lat_dd,
		  station_lon_dd,
		  station_elev_m
		)

	  rv$stations_sf <- sf::st_as_sf(
		stations_df,
		coords = c("station_lon_dd", "station_lat_dd"),
		crs = 4326,
		remove = FALSE
	  )

	  # Site → station lines
	  line_list <- lapply(seq_len(nrow(rv$result)), function(i) {

		r <- rv$result[i,]

		coords <- matrix(
		  c(
			r$lon, r$lat,
			r$station_lon_dd, r$station_lat_dd
		  ),
		  ncol = 2,
		  byrow = TRUE
		)

		sf::st_linestring(coords)
	  })

	rv$lines_sf <- tryCatch({

	  sf::st_sf(
		rv$result,
		geometry = sf::st_sfc(line_list, crs = 4326)
	  )

	}, error = function(e) {

	  cat(
		paste(Sys.time(), "LINE CREATION FAILED:", e$message, "\n"),
		file = file.path(outdir, "error_log.txt"),
		append = TRUE
	  )

	  NULL
	})
	  
		# Precompute colours (distance-based)
		rv$lines_sf$link_col <- get_link_color(
		  rv$lines_sf$dist_km,
		  input$cb_mode
		)
	}

	# Reactive map rendering updates automatically (responds to QA toggle)
	observe({

	  # Clear map if no results
	  if (is.null(rv$result) || nrow(rv$result) == 0) {

		leafletProxy("map") %>%
		  clearGroup("Grid point for site") %>%
		  clearGroup("Patched point station") %>%
		  clearGroup("Site → Station links")

		return(NULL)
	  }

	
	# Recalculate colours when mode changes
	rv$lines_sf$link_col <- get_link_color(
	  rv$lines_sf$dist_km,
	  input$cb_mode
	)

	# Clear old layers
	m <- leafletProxy("map") %>%
	clearGroup("Grid point for site") %>%
	clearGroup("Patched point station") %>%
	clearGroup("Site → Station links")


	# ---------------------------------------------------
	# Add site points
	# ---------------------------------------------------
	  m <- m %>%
		addCircleMarkers(
		  data = rv$result,
		  layerId = ~paste0("site:", file_key),
		  lng = ~lon,
		  lat = ~lat,
		  color = ~if (isTRUE(input$cb_mode)) "#E69F00" else "blue",
		  radius = if (isTRUE(input$qa_mode)) 6 else 5,
		  fillOpacity = 0.9,
		  group = "Grid point for site",

		# Hover tooltip
		label = lapply(seq_len(nrow(rv$result)), function(i) {
		  htmltools::HTML(
			paste0(
			  "<b>Site:</b> ", rv$result$id[i],
			  "<br><b>Station:</b> ", rv$result$station[i],
			  "<br><b>Distance km:</b> ", round(rv$result$dist_km[i], 1),
			  "<br><b>Site elevation (m):</b> ",
			  ifelse(is.na(rv$result$site_elev_m[i]), "NA", rv$result$site_elev_m[i]),
			  "<br><b>Station elevation (m):</b> ", rv$result$station_elev_m[i]
			)
		  )
		}),
		labelOptions = labelOptions(
		  direction = "auto",
		  style = list(
			"font-size" = "12px",
			"background-color" = "white",
			"padding" = "4px",
			"border-radius" = "4px"
		  )
		),
		popup = lapply(seq_len(nrow(rv$result)), function(i) {
		  paste0(
			"<b>Site:</b> ", rv$result$id[i],
			"<br><b>Station:</b> ", rv$result$station[i],
			"<br><b>Distance km:</b> ", round(rv$result$dist_km[i], 1),
			"<br><b>Site elevation (m):</b> ",
		    ifelse(is.na(rv$result$site_elev_m[i]), "NA", rv$result$site_elev_m[i]),
		    "<br><b>Station elevation (m):</b> ", rv$result$station_elev_m[i]	
		  )
		})
		) %>%

		# ---------------------------------------------------
		# Add station points
		# ---------------------------------------------------
		addCircleMarkers(
		  data = rv$stations_sf,
		  layerId = ~station_id,
		  color = ~if (isTRUE(input$cb_mode)) "#0072B2" else "green",
		  radius = if (isTRUE(input$qa_mode)) 6 else 5,
		  fillOpacity = 0.9,
		  group = "Patched point station",

		# Hover tooltips
		label = lapply(seq_len(nrow(rv$stations_sf)), function(i) {
		  htmltools::HTML(
			paste0(
			  "<b>Station:</b> ", rv$stations_sf$station[i],
			  "<br><b>ID:</b> ", rv$stations_sf$station_id[i],
			  "<br><b>State:</b> ", rv$stations_sf$station_state[i],
			  "<br><b>Elevation (m):</b> ", ifelse(is.na(rv$stations_sf$station_elev_m[i]), "NA", rv$stations_sf$station_elev_m[i])
			)
		  )
		}),

		labelOptions = labelOptions(
		  direction = "auto",
		  style = list(
			"font-size" = "12px",
			"background-color" = "white",
			"padding" = "4px",
			"border-radius" = "4px"
		  )
		),

		# Existing popup
		popup = lapply(seq_len(nrow(rv$stations_sf)), function(i) {
		  paste0(
			"<b>Station:</b> ", rv$stations_sf$station[i],
			"<br><b>ID:</b> ", rv$stations_sf$station_id[i],
			"<br><b>State:</b> ", rv$stations_sf$station_state[i],
			"<br><b>Elevation (m):</b> ", ifelse(is.na(rv$stations_sf$station_elev_m[i]), "NA", rv$stations_sf$station_elev_m[i])
		  )
		})
		) %>%

		# ---------------------------------------------------
		# Add site → station lines (QA-aware)
		# ---------------------------------------------------
		addPolylines(
		  data = rv$lines_sf,
		  color = ~if (isTRUE(input$qa_mode)) link_col else "orange",
		  weight = if (isTRUE(input$qa_mode)) 2 else 1,
		  opacity = 0.8,
		  group = "Site → Station links",
		  highlightOptions = highlightOptions(
			color = "red",
			weight = 4,
			bringToFront = TRUE
		  ),
		  
		  # Hover tooltip - click for station and site summary details
		  label = "Click for summary details",
		  labelOptions = labelOptions(
			direction = "auto",
			style = list(
			  "font-size" = "11px",
			  "background-color" = "white",
			  "padding" = "3px 6px",
			  "border-radius" = "4px"
			)
		  ),
		  popup = ~paste0(
			"<b>Site:</b> ", id,
			"<br><b>Station:</b> ", station,
			"<br><b>Distance (km):</b> ", dist_km,
			"<br><br>",
			"<b>Site coords:</b> ", round(lat,4), ", ", round(lon,4),
			"<br><b>Site elevation (m):</b> ", ifelse(is.na(site_elev_m), "NA", site_elev_m),
			"<br><br>",
			"<b>Station coords:</b> ", station_lat_dd, ", ", station_lon_dd,
			"<br><b>Station elevation (m):</b> ", station_elev_m,
			"<br><br>",
			"<b>Grid (Site) URL:</b><br>",
			"<a href='", drill_url, "' target='_blank'>Open request</a>",
			"<br><br>",		
			"<b>PATCH (Station) URL:</b><br>",
			"<a href='", patch_url, "' target='_blank'>Open request</a>"
		  )
		)

	# ---------------------------------------------------
	# Add distance labels to map (QA mode distance (km) along each link line
	# - Positioned at midpoint between site and station
	# ---------------------------------------------------
	  if (isTRUE(input$qa_mode)) {
	  
		leafletProxy("map") %>%
		  addLabelOnlyMarkers(
			data = rv$result,
			
			# Position label at midpoint of line
			lng = ~ (lon + station_lon_dd)/2,
			lat = ~ (lat + station_lat_dd)/2,
			
			# Label text (distance) and styling options
			label = ~paste0(dist_km, " km"),
			labelOptions = labelOptions(
			  noHide = TRUE,
			  textOnly = TRUE,
			  style = list(
				"font-size" = "10px",
				"font-weight" = "bold",
				"color" = "black"
			  )
			),
			group = "Site → Station links"
		  )
	  }

	})
	
	# ---------------------------------------------------
	# Map click interaction
	# - Zooms map based on clicked feature
	# ---------------------------------------------------
	observeEvent(input$map_marker_click, {

	  click <- input$map_marker_click
	  req(click$id)

	  # Case 1: Site clicked - zoom to site + its station
	  selected_site <- rv$result[paste0("site:", rv$result$file_key) == click$id, ]

	  if (nrow(selected_site) > 0) {

		leafletProxy("map") %>%
		  fitBounds(
			lng1 = min(selected_site$lon, selected_site$station_lon_dd),
			lat1 = min(selected_site$lat, selected_site$station_lat_dd),
			lng2 = max(selected_site$lon, selected_site$station_lon_dd),
			lat2 = max(selected_site$lat, selected_site$station_lat_dd)
		  )

		return(NULL)
	  }

	# Case 2: Station clicked - Zoom to all sites linked to that station
	  selected_station <- rv$result[rv$result$station_id == click$id, ]

	  if (nrow(selected_station) > 0) {

		leafletProxy("map") %>%
		  fitBounds(
			lng1 = min(c(selected_station$lon, selected_station$station_lon_dd), na.rm = TRUE),
			lat1 = min(c(selected_station$lat, selected_station$station_lat_dd), na.rm = TRUE),
			lng2 = max(c(selected_station$lon, selected_station$station_lon_dd), na.rm = TRUE),
			lat2 = max(c(selected_station$lat, selected_station$station_lat_dd), na.rm = TRUE)
		  )

	  }

	})


  })

	# ---------------------------------------------------
	# Download a summary CSV
	# ---------------------------------------------------
	output$download <- downloadHandler(
      filename="silo_station_summary.csv",
      content=function(file){
      write_csv(rv$result,file)
    }
  )

	# ---------------------------------------------------
	# Download GIS GeoPackage
	# Combines all spatial layers into one file
	# ---------------------------------------------------
	output$download_gpkg <- downloadHandler(

	  filename = function() {
		paste0("silo_gis_layers_", Sys.Date(), ".gpkg")
	  },

	  content = function(file) {

		# Always overwrite existing file
		if (file.exists(file)) file.remove(file)

		# Convert results to spatial points
		if (!is.null(rv$result) && nrow(rv$result) > 0) {

		  results_sf <- sf::st_as_sf(
			rv$result,
			coords = c("lon", "lat"),
			crs = 4326,
			remove = FALSE
		  )

		  # Clean encoding (prevents issues)
		  results_sf[] <- lapply(results_sf, function(x) {
			if (is.character(x)) iconv(x, from = "UTF-8", to = "UTF-8")
			else x
		  })
		}

		# Combine all point sources safely
		pts_all <- bind_rows(rv$pts_manual, rv$pts_file, rv$centroids)


		# Write input points layer
		if (!is.null(pts_all) && nrow(pts_all) > 0) {
		  sf::st_write(
			pts_all,
			file,
			layer = "input_points",
			delete_layer = TRUE,
			quiet = TRUE
		  )
		}

		# Write polygons layer separately
		if (!is.null(rv$polys) && nrow(rv$polys) > 0) {
		  sf::st_write(
			rv$polys,
			file,
			layer = "input_polygons",
			append = TRUE,
			quiet = TRUE
		  )
		}


		# Write results
		if (exists("results_sf")) {
		  sf::st_write(
			results_sf,
			file,
			layer = "results_points",
			append = TRUE,
			quiet = TRUE
		  )
		}

		# Write states
		sf::st_write(
		  aus_states,
		  file,
		  layer = "states",
		  append = TRUE,
		  quiet = TRUE
		)
		
		# Write stations
		if (!is.null(rv$stations_sf)) {
		  sf::st_write(
			rv$stations_sf,
			file,
			layer = "stations",
			append = TRUE,
			quiet = TRUE
		  )
		}
		
		# Write lines
		if (!is.null(rv$lines_sf)) {
		  sf::st_write(
			rv$lines_sf,
			file,
			layer = "site_to_station_lines",
			append = TRUE,
			quiet = TRUE
		  )
		}
	  }
	)


	# Status display - shows app state (ready or completed)
	output$status <- renderText({

	  if (is.null(rv$result)) {
		return("Ready")
	  }

	  if (isTRUE(input$ignore_manifest)) {

		paste(
		  "Completed:",
		  nrow(rv$result),
		  "sites | Manifest bypassed"
		)

	  } else {

		paste(
		  "Completed:",
		  nrow(rv$result),
		  "sites"
		)

	  }

	})
	
	# Output directory display - shows where files were saved
	 output$output_path <- renderText({
	  if (is.null(rv$result)) {
		return("Run processing to generate outputs")
	  }

	  paste0("Output directory:\n", native_path(input$outdir))
	})
 
}

shinyApp(ui, server)
