# Shiny Shapefile Dashboard

An interactive R Shiny dashboard for visualizing and exploring multiple shapefiles that served as input into the Gulf of California Atlantis ecosystem model.
## Features

- **Interactive Map Visualization**: View all shapefiles on an interactive Leaflet map
- **Layer Control**: Toggle individual layers on/off using sidebar checkboxes
- **Zoom & Pan**: Full map navigation with zoom controls and reset button
- **Data Tables**: View attribute data for each shapefile in a searchable, sortable table
- **Category Organization**: Layers grouped by category for easy navigation
- **Tidyverse Conventions**: Built using modern R tidyverse practices

## Data Categories

The dashboard includes the following shapefile categories:

1. **Comunidades pesqueras** (Fishing Communities)
2. **Habitats biogénicos** (Biogenic Habitats)
   - Coral reefs
   - Black coral
   - Rhodolith beds
   - Coastal wetlands
   - Seagrass meadows
   - Mangroves
3. **Habitats físicos** (Physical Habitats)
   - Rocky reefs
   - Bathymetry
   - Hydrologic basins
   - Islands
   - Marine geomorphology
   - Seamounts
4. **Regionalización** (Management areas)
   - Natural Protected Protected Areas
   - Voluntary areas for conservation
   - Northern Gulf of California Atlantis model polygons
   - Proposed polygon for the Atlantis-Gulf of California model
   - Program for Ecological Marine Management (Programa de Ordenamiento Ecologico Marino del Golfo de California (POEM)) 
   - Vaquita refuge
   - Ocean Health Index for the Gulf of California areas
   - Priority marine regions
   
5. **Zonas de pesca** (Fishery Zones)
   - Fishery zones from multiple research studies
   - Fisheries refuges

## Installation

### Required R Packages

Install the required packages by running:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "leaflet",
  "sf",
  "dplyr",
  "purrr",
  "DT",
  "stringr"
))
```

### System Requirements

- R version 4.0 or higher
- GDAL library (for spatial data handling)

## Usage

### Running the Dashboard

1. Open R or RStudio
2. Set your working directory to the project folder:
   ```r
   setwd("path/to/shiny_dashboard")
   ```
3. Run the app:
   ```r
   shiny::runApp()
   ```

Alternatively, in RStudio, open `app.R` and click the "Run App" button.

### Using the Dashboard

#### Map View Tab
- Use the checkboxes in the sidebar to activate/deactivate layers
- Click on map features to see popup information with attributes
- Use mouse wheel or +/- buttons to zoom
- Click and drag to pan the map
- Click "Reset Zoom" to return to the default view

#### Data Tables Tab
- Select a layer from the dropdown menu
- View all attribute data in a searchable, sortable table
- Use the search boxes at the top of each column to filter data
- Export data using the Copy, CSV, or Excel buttons

#### About Tab
- View information about the dashboard and data categories

## Project Structure

```
shiny_dashboard/
├── app.R                 # Main Shiny application
├── README.md            # This file
└── shapefiles/          # Directory containing all shapefiles
    └── Capas finales/   # Final layers
        ├── Comunidades pesqueras/
        ├── Habitats biogénicos/
        ├── Habitats físicos/
        ├── Polígonos de conservación y batimetría/
        └── Zonas de pesca/
```

## Technical Details

### Tidyverse Conventions

The application follows tidyverse conventions:
- Uses `dplyr` for data manipulation
- Uses `purrr` for functional programming (map functions)
- Uses `stringr` for string operations
- Uses pipe operators (`%>%`) for readable code flow
- Uses tibbles for data frames

### Spatial Data Handling

- All shapefiles are automatically detected and loaded
- Coordinate systems are transformed to WGS84 (EPSG:4326) for web mapping
- Supports point, line, and polygon geometries
- Error handling for corrupted or invalid shapefiles

### Performance

- Shapefiles are loaded once at startup
- Map updates use Leaflet proxy for efficient rendering
- Large datasets are handled with pagination in data tables

## Troubleshooting

### Common Issues

**Error loading shapefiles:**
- Ensure all shapefile components (.shp, .shx, .dbf, .prj) are present
- Check that the `shapefiles` directory is in the correct location

**Map not displaying:**
- Check your internet connection (required for basemap tiles)
- Ensure the `leaflet` package is properly installed

**Slow performance:**
- Try activating fewer layers simultaneously
- Consider simplifying complex geometries if needed

## License

This dashboard is provided as-is for data visualization purposes.

## Contact

For questions or issues, please contact the project maintainer.
