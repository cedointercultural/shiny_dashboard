# Shiny Dashboard for Shapefile Visualization
# Using tidyverse conventions

library(shiny)
library(shinydashboard)
library(leaflet)
library(sf)
library(dplyr)
library(purrr)
library(DT)
library(stringr)

# Function to find all shapefiles recursively
find_shapefiles <- function(base_path = "shapefiles") {
  shp_files <- list.files(
    path = base_path,
    pattern = "\\.shp$",
    recursive = TRUE,
    full.names = TRUE
  )

  # Create a tibble with shapefile information
  tibble(
    path = shp_files,
    name = basename(shp_files) %>% str_remove("\\.shp$"),
    category = dirname(shp_files) %>% basename(),
    full_category = dirname(shp_files) %>%
      str_remove(paste0("^", base_path, "/")) %>%
      str_remove("^Capas finales/")
  ) %>%
    arrange(full_category, name)
}

# Load all shapefiles
load_shapefile_data <- function(shapefile_info) {
  result <- shapefile_info %>%
    mutate(
      data = map2(path, name, ~{
        tryCatch({
          cat("Loading:", .y, "from", .x, "\n")
          shp <- st_read(.x, quiet = TRUE)
          cat("  Original geometry:", class(st_geometry(shp))[1], "\n")
          cat("  Features:", nrow(shp), "\n")

          # Check if CRS exists
          if (is.na(st_crs(shp))) {
            cat("  WARNING: No CRS found, assuming WGS84 (EPSG:4326)\n")
            st_crs(shp) <- 4326
            shp_transformed <- shp
          } else {
            cat("  CRS:", st_crs(shp)$input, "\n")
            # Transform to WGS84 if not already
            crs_epsg <- tryCatch(st_crs(shp)$epsg, error = function(e) NA)
            if (is.na(crs_epsg) || crs_epsg != 4326) {
              shp_transformed <- tryCatch({
                st_transform(shp, 4326)
              }, error = function(e) {
                cat("  WARNING: Transform failed, assuming already in WGS84\n")
                st_crs(shp) <- 4326
                shp
              })
              cat("  Transformed to WGS84\n")
            } else {
              shp_transformed <- shp
              cat("  Already in WGS84\n")
            }
          }

          cat("  Final geometry:", class(st_geometry(shp_transformed))[1], "\n")
          cat("  ✓ Successfully loaded\n")
          shp_transformed
        }, error = function(e) {
          cat("  ✗ ERROR:", e$message, "\n")
          NULL
        })
      }),
      is_valid = map_lgl(data, ~!is.null(.x))
    )

  # Show summary
  cat("\n=== LOADING SUMMARY ===\n")
  cat("Total shapefiles found:", nrow(shapefile_info), "\n")
  cat("Successfully loaded:", sum(result$is_valid), "\n")
  cat("Failed to load:", sum(!result$is_valid), "\n")

  if (sum(!result$is_valid) > 0) {
    cat("\nFailed layers:\n")
    failed <- result %>% filter(!is_valid)
    for (i in 1:nrow(failed)) {
      cat("  -", failed$name[i], "\n")
    }
  }

  # Show loaded layers with geometry types
  cat("\nLoaded layers:\n")
  loaded <- result %>% filter(is_valid)
  for (i in 1:nrow(loaded)) {
    geom_class <- class(st_geometry(loaded$data[[i]]))[1]
    geom_types <- st_geometry_type(loaded$data[[i]]) %>% as.character() %>% unique() %>% paste(collapse=", ")
    cat(sprintf("  %2d. %-40s [%s] (%s)\n", i, loaded$name[i], geom_types, loaded$full_category[i]))
  }
  cat("======================\n\n")

  result %>% filter(is_valid)
}

# UI
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = tags$span(
      tags$img(
        src = "CEDO-logo.png",
        height = "36px",
        style = "vertical-align: middle; margin-right: 8px;"
      ),
      tags$span(
        "Insumos al modelo ecosistémico Atlantis-Golfo de California",
        style = "font-size: 11px; vertical-align: middle; white-space: normal; line-height: 1.3;"
      )
    ),
    titleWidth = 370
  ),

  dashboardSidebar(
    width = 370,
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("Mapas", tabName = "map", icon = icon("map"), selected = TRUE),
      menuItem("Bajar datos", tabName = "tables", icon = icon("table")),
      menuItem("Documentación", tabName = "docs", icon = icon("file-pdf")),
      menuItem("Instrucciones", tabName = "about", icon = icon("info-circle"))
    ),

    hr(),
    h4("Controles de capas", style = "padding-left: 15px;"),

    uiOutput("layer_checkboxes"),

    hr(),

    hr(),
    actionButton("zoom_reset", "Reset Zoom", icon = icon("home"),
                 style = "margin-left: 15px; margin-bottom: 10px;")
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { background-color: #ecf0f5; }
        .box { margin-bottom: 20px; }
        .layer-group {
          background-color: #f9f9f9;
          padding: 10px;
          margin: 5px 0;
          border-radius: 5px;
        }
        .layer-group h5 {
          margin-top: 0;
          color: #3c8dbc;
          font-weight: bold;
        }
        .layer-group .checkbox label {
          color: #333333 !important;
          font-weight: normal;
        }
        .sidebar .checkbox label {
          color: #333333 !important;
        }
        .skin-blue .sidebar label {
          color: #333333 !important;
        }
        .leaflet-tooltip {
          background-color: rgba(255, 255, 255, 0.95);
          border: 2px solid #2c3e50;
          border-radius: 4px;
          color: #2c3e50 !important;
          font-weight: bold;
          font-size: 13px;
          padding: 6px 10px;
          box-shadow: 0 2px 4px rgba(0,0,0,0.3);
        }
        .leaflet-tooltip:before {
          border-top-color: #2c3e50;
        }
        #map {
          height: 700px !important;
          width: 100% !important;
          position: relative !important;
        }
        .leaflet-container {
          height: 100% !important;
          width: 100% !important;
        }
        .main-sidebar, .left-side {
          overflow-y: auto !important;
          height: 100vh !important;
          position: fixed !important;
        }
        .sidebar {
          overflow-y: auto !important;
          height: calc(100vh - 50px) !important;
        }
      "))
    ),

    tabItems(
      # Map tab
      tabItem(
        tabName = "map",
        fluidRow(
          box(
            width = 12,
            title = "Mapa interactivo",
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("map", height = "700px")
          )
        )
      ),

      # Tables tab
      tabItem(
        tabName = "tables",
        fluidRow(
          box(
            width = 12,
            title = "Select Layer to View Data",
            status = "primary",
            solidHeader = TRUE,
            selectInput("table_layer", "Choose a layer:", choices = NULL),
            downloadButton("download_shp", "Descargar ZIP",
                           icon = icon("download"),
                           style = "margin-bottom: 10px;"),
            hr(),
            DTOutput("data_table")
          )
        )
      ),

      # Docs tab
      tabItem(
        tabName = "docs",
        fluidRow(
          box(
            width = 12,
            title = "Documentación",
            status = "primary",
            solidHeader = TRUE,
            p("Descargue el documento con las fuentes de las capas espaciales."),
            downloadButton("download_pdf", "Descargar PDF",
                           icon = icon("file-pdf"))
          )
        )
      ),

      # About tab
      tabItem(
        tabName = "about",
        fluidRow(
          box(
            width = 12,
            title = "Acerca de este Panel",
            status = "info",
            solidHeader = TRUE,
            h4("Panel de Visualización de Shapefiles"),
            p("Este panel interactivo le permite explorar datos espaciales de múltiples shapefiles."),
            h5("Características:"),
            tags$ul(
              tags$li("Active o desactive capas individuales usando los controles de la barra lateral"),
              tags$li("Mapa interactivo con capacidades de zoom y desplazamiento"),
              tags$li("Visualice datos de atributos para cada capa en formato de tabla"),
              tags$li("Organizado por categoría para facilitar la navegación"),
              tags$li("Colores automáticos por categoría para capas con múltiples tipos")
            ),
            h5("Categorías de Datos:"),
            tags$ul(
              tags$li("Comunidades pesqueras"),
              tags$li("Contaminantes"),
              tags$li("Hábitats biogénicos"),
              tags$li("Hábitats físicos"),
              tags$li("Regionalización"),
              tags$li("Zonas de pesca")
            ),
            h5("Cómo Usar:"),
            tags$ul(
              tags$li("Use las casillas de verificación en la barra lateral para activar/desactivar capas"),
              tags$li("Haga clic en las características del mapa para ver información detallada"),
              tags$li("Las capas con múltiples categorías se colorean automáticamente con una leyenda"),
              tags$li("Use el botón 'Reset Zoom' para volver a la vista predeterminada"),
              tags$li("Vaya a la pestaña 'Data Tables' para ver y exportar datos de atributos")
            )
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {

  cat("SERVER FUNCTION STARTED\n")

  # Initialize map FIRST - before any other code
  cat("ABOUT TO CREATE MAP OUTPUT\n")
  output$map <- renderLeaflet({
    cat("=== MAP IS RENDERING ===\n")
    print("Creating leaflet map...")
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addTiles(
        urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors'
      ) %>%
      setView(lng = -110, lat = 27, zoom = 6) %>%
      print("Leaflet map created")
    print(class(m))
    m
  })
  cat("MAP OUTPUT CREATED\n")

  # Force output to be sent
  outputOptions(output, "map", suspendWhenHidden = FALSE)
  cat("MAP OUTPUT OPTIONS SET\n")

  # Reactive values
  rv <- reactiveValues(
    shapefile_info = NULL,
    shapefile_data = NULL,
    map_proxy = NULL,
    active_polygon_layers = character(0)
  )

  # Load shapefiles on startup
  observe({
    withProgress(message = 'Loading shapefiles...', value = 0, {
      rv$shapefile_info <- find_shapefiles()
      incProgress(0.5)
      rv$shapefile_data <- load_shapefile_data(rv$shapefile_info)
      incProgress(1)
    })
  })

  # Generate layer checkboxes grouped by category
  output$layer_checkboxes <- renderUI({
    req(rv$shapefile_data)

    # Add a global index to preserve row numbers
    data_with_index <- rv$shapefile_data %>%
      mutate(global_index = row_number())

    data_with_index %>%
      group_by(full_category) %>%
      group_split() %>%
      map(~{
        category_name <- .x$full_category[1]

        div(
          class = "layer-group",
          h5(category_name),
          map2(.x$name, .x$global_index, ~{
            layer_name <- .x
            layer_idx <- .y
            layer_data <- rv$shapefile_data$data[[layer_idx]]

            # Check if this is a polygon layer
            is_polygon <- FALSE
            if (!is.null(layer_data)) {
              geom_types <- st_geometry_type(layer_data) %>% as.character() %>% unique()
              is_polygon <- any(grepl("POLYGON", geom_types))
            }

            # Create checkbox with optional color selector
            if (is_polygon) {
              div(
                checkboxInput(
                  inputId = paste0("layer_", layer_idx),
                  label = layer_name,
                  value = FALSE
                ),
                # Add color column selector inline for polygon layers
                conditionalPanel(
                  condition = paste0("input.layer_", layer_idx),
                  div(
                    style = "margin-left: 20px; margin-top: -10px; margin-bottom: 10px;",
                    selectInput(
                      inputId = paste0("color_col_", layer_idx),
                      label = "Color por:",
                      choices = c("Ninguno" = "none"),
                      selected = "none",
                      width = "100%"
                    )
                  )
                )
              )
            } else {
              checkboxInput(
                inputId = paste0("layer_", layer_idx),
                label = layer_name,
                value = FALSE
              )
            }
          })
        )
      })
  })

  # Update color column choices when polygon layers are activated
  observe({
    req(rv$shapefile_data)

    walk(seq_len(nrow(rv$shapefile_data)), ~{
      layer_idx <- .x
      layer_id <- paste0("layer_", layer_idx)

      if (!is.null(input[[layer_id]]) && input[[layer_id]]) {
        layer_data <- rv$shapefile_data$data[[layer_idx]]
        geom_types <- st_geometry_type(layer_data) %>% as.character() %>% unique()

        if (any(grepl("POLYGON", geom_types))) {
          attrs_df <- st_drop_geometry(layer_data)
          col_choices <- c("Ninguno" = "none", setNames(names(attrs_df), names(attrs_df)))

          updateSelectInput(
            session,
            paste0("color_col_", layer_idx),
            choices = col_choices
          )
        }
      }
    })
  })

  # Update table layer choices
  observe({
    req(rv$shapefile_data)

    choices <- setNames(
      seq_len(nrow(rv$shapefile_data)),
      paste0(rv$shapefile_data$full_category, " - ", rv$shapefile_data$name)
    )

    updateSelectInput(session, "table_layer", choices = choices)
  })

  # Store map proxy - initialize immediately
  observe({
    rv$map_proxy <- leafletProxy("map")
  })

  # Color palette for different layers
  get_layer_color <- function(index) {
    colors <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00",
                "#ffff33", "#a65628", "#f781bf", "#999999", "#66c2a5",
                "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f")
    colors[(index %% length(colors)) + 1]
  }

  # Update map layers based on checkbox inputs
  observe({
    req(rv$shapefile_data, rv$map_proxy)

    # Iterate through all layers
    walk(seq_len(nrow(rv$shapefile_data)), ~{
      layer_id <- paste0("layer_", .x)
      layer_name <- rv$shapefile_data$name[.x]
      layer_data <- rv$shapefile_data$data[[.x]]

      if (!is.null(input[[layer_id]])) {
        if (input[[layer_id]]) {
          # Add layer
          tryCatch({
            color <- get_layer_color(.x)

            # Get detailed geometry information
            geom <- st_geometry(layer_data)
            geom_class <- class(geom)
            geom_types <- st_geometry_type(geom) %>% as.character() %>% unique()

            # Debug: print ALL geometry information
            cat("\n=== Layer:", layer_name, "===\n")
            cat("  Geometry class:", paste(geom_class, collapse=", "), "\n")
            cat("  Geometry types:", paste(geom_types, collapse=", "), "\n")
            cat("  Number of features:", nrow(layer_data), "\n")

            # Create popup content for each feature
            attrs_df <- st_drop_geometry(layer_data)
            popup_content <- if (ncol(attrs_df) > 0) {
              apply(attrs_df, 1, function(row) {
                # Convert row to character and handle NA values
                row_clean <- sapply(row, function(x) {
                  if (is.na(x)) return("NA")
                  as.character(x)
                })
                paste(
                  paste0("<b>", layer_name, "</b><br/>"),
                  paste(names(attrs_df), row_clean, sep = ": ", collapse = "<br/>")
                )
              })
            } else {
              rep(layer_name, nrow(layer_data))
            }

            # Create label options with dark text
            label_opts <- labelOptions(
              style = list(
                "color" = "#2c3e50",
                "font-weight" = "bold",
                "font-size" = "13px",
                "background-color" = "rgba(255, 255, 255, 0.95)",
                "border" = "2px solid #2c3e50",
                "border-radius" = "4px",
                "padding" = "6px 10px",
                "box-shadow" = "0 2px 4px rgba(0,0,0,0.3)"
              )
            )

            # Render based on actual geometry type
            if (any(grepl("POLYGON", geom_types))) {
              cat("  -> Rendering as POLYGONS\n")

              attrs_df <- st_drop_geometry(layer_data)

              # Check if user selected a color column
              color_col_input <- paste0("color_col_", .x)
              selected_col <- if (!is.null(input[[color_col_input]])) input[[color_col_input]] else "none"

              cat("  -> Selected color column:", selected_col, "\n")

              # Use selected column if valid, otherwise use single color
              if (selected_col != "none" && selected_col %in% names(attrs_df)) {
                unique_cats <- unique(attrs_df[[selected_col]])
                unique_cats <- unique_cats[!is.na(unique_cats)]

                # Only use categorical coloring if reasonable number of categories
                if (length(unique_cats) > 1 && length(unique_cats) <= 20) {
                  cat("  -> Coloring by", length(unique_cats), "categories in column:", selected_col, "\n")

                  # Create color palette
                  pal <- colorFactor(
                    palette = "Set3",
                    domain = unique_cats
                  )

                  rv$map_proxy %>%
                    addPolygons(
                      data = layer_data,
                      group = layer_name,
                      fillColor = ~pal(attrs_df[[selected_col]]),
                      fillOpacity = 0.6,
                      color = "#444444",
                      weight = 1.5,
                      opacity = 0.9,
                      popup = popup_content,
                      label = ~attrs_df[[selected_col]],
                      labelOptions = label_opts,
                      highlightOptions = highlightOptions(
                        weight = 3,
                        color = "#FFFFFF",
                        fillOpacity = 0.8,
                        bringToFront = TRUE
                      )
                    ) %>%
                    addLegend(
                      position = "bottomright",
                      pal = pal,
                      values = unique_cats,
                      title = paste(layer_name, "-", selected_col),
                      layerId = paste0(layer_name, "_legend"),
                      opacity = 0.8
                    )
                } else {
                  # Too many or too few categories, use single color
                  cat("  -> Too many/few categories, using single color\n")
                  rv$map_proxy %>%
                    addPolygons(
                      data = layer_data,
                      group = layer_name,
                      fillColor = color,
                      fillOpacity = 0.5,
                      color = color,
                      weight = 2,
                      opacity = 0.9,
                      popup = popup_content,
                      label = layer_name,
                      labelOptions = label_opts,
                      highlightOptions = highlightOptions(
                        weight = 4,
                        color = "#FFFFFF",
                        fillOpacity = 0.7,
                        bringToFront = TRUE
                      )
                    )
                }
              } else if (selected_col == "none") {
                # No column selected — outline only, no fill
                cat("  -> Outline only (no fill)\n")
                rv$map_proxy %>%
                  addPolygons(
                    data = layer_data,
                    group = layer_name,
                    fillColor = color,
                    fillOpacity = 0,
                    color = color,
                    weight = 2,
                    opacity = 0.9,
                    popup = popup_content,
                    label = layer_name,
                    labelOptions = label_opts,
                    highlightOptions = highlightOptions(
                      weight = 4,
                      color = color,
                      fillOpacity = 0,
                      bringToFront = TRUE
                    )
                  )
              } else {
                # Invalid column selected, use single color
                cat("  -> Using single color\n")
                rv$map_proxy %>%
                  addPolygons(
                    data = layer_data,
                    group = layer_name,
                    fillColor = color,
                    fillOpacity = 0.5,
                    color = color,
                    weight = 2,
                    opacity = 0.9,
                    popup = popup_content,
                    label = layer_name,
                    labelOptions = label_opts,
                    highlightOptions = highlightOptions(
                      weight = 4,
                      color = "#FFFFFF",
                      fillOpacity = 0.7,
                      bringToFront = TRUE
                    )
                  )
              }
            } else if (any(grepl("LINESTRING", geom_types))) {
              cat("  -> Rendering as LINES\n")
              rv$map_proxy %>%
                addPolylines(
                  data = layer_data,
                  group = layer_name,
                  color = color,
                  weight = 3,
                  opacity = 0.8,
                  popup = popup_content,
                  label = layer_name,
                  labelOptions = label_opts
                )
            } else if (any(grepl("POINT", geom_types))) {
              cat("  -> Rendering as POINTS\n")

              # Handle MULTIPOINT by casting to POINT
              if (any(grepl("MULTIPOINT", geom_types))) {
                cat("  -> Converting MULTIPOINT to POINT\n")
                layer_data <- st_cast(layer_data, "POINT")

                # Recreate popup content for expanded data
                attrs_df <- st_drop_geometry(layer_data)
                popup_content <- if (ncol(attrs_df) > 0) {
                  apply(attrs_df, 1, function(row) {
                    row_clean <- sapply(row, function(x) {
                      if (is.na(x)) return("NA")
                      as.character(x)
                    })
                    paste(
                      paste0("<b>", layer_name, "</b><br/>"),
                      paste(names(attrs_df), row_clean, sep = ": ", collapse = "<br/>")
                    )
                  })
                } else {
                  rep(layer_name, nrow(layer_data))
                }
              }

              rv$map_proxy %>%
                addCircleMarkers(
                  data = layer_data,
                  group = layer_name,
                  radius = 6,
                  color = color,
                  fillColor = color,
                  fillOpacity = 0.7,
                  weight = 2,
                  popup = popup_content,
                  label = layer_name,
                  labelOptions = label_opts
                )
            } else {
              cat("  -> Unknown geometry type, skipping\n")
            }
            cat("  -> Successfully added layer\n")
          }, error = function(e) {
            cat("ERROR adding layer:", layer_name, "-", e$message, "\n")
            showNotification(
              paste("Error adding layer:", layer_name, "-", e$message),
              type = "error",
              duration = 5
            )
          })
        } else {
          # Remove layer and its legend
          rv$map_proxy %>%
            clearGroup(layer_name) %>%
            removeControl(layerId = paste0(layer_name, "_legend"))
        }
      }
    })
  })

  # Reset zoom
  observeEvent(input$zoom_reset, {
    req(rv$map_proxy)
    rv$map_proxy %>%
      setView(lng = -110, lat = 27, zoom = 6)
  })

  # Download shapefile as ZIP
  output$download_shp <- downloadHandler(
    filename = function() {
      req(input$table_layer, rv$shapefile_data)
      layer_index <- as.numeric(input$table_layer)
      paste0(rv$shapefile_data$name[layer_index], ".zip")
    },
    content = function(file) {
      req(input$table_layer, rv$shapefile_data)
      layer_index <- as.numeric(input$table_layer)
      shp_path <- rv$shapefile_data$path[layer_index]

      shp_dir  <- dirname(shp_path)
      base_name <- tools::file_path_sans_ext(basename(shp_path))
      related_files <- list.files(
        path    = shp_dir,
        pattern = paste0("^", base_name, "\\."),
        full.names = TRUE
      )

      tmp_dir <- tempfile()
      dir.create(tmp_dir)
      file.copy(related_files, tmp_dir)
      utils::zip(
        zipfile = file,
        files   = file.path(tmp_dir, basename(related_files)),
        flags   = "-j"
      )
    }
  )

  # Download documentation PDF
  output$download_pdf <- downloadHandler(
    filename = function() "spatial_layer_sources.pdf",
    content  = function(file) {
      file.copy("spatial_layer_sources.pdf", file)
    },
    contentType = "application/pdf"
  )

  # Display data table
  output$data_table <- renderDT({
    req(input$table_layer, rv$shapefile_data)

    layer_index <- as.numeric(input$table_layer)
    layer_data <- rv$shapefile_data$data[[layer_index]]

    if (!is.null(layer_data)) {
      # Convert to regular data frame and remove geometry for display
      df <- layer_data %>%
        st_drop_geometry() %>%
        as.data.frame()

      datatable(
        df,
        options = list(
          pageLength = 25,
          scrollX = TRUE,
          autoWidth = TRUE,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel')
        ),
        rownames = FALSE,
        filter = 'top',
        extensions = 'Buttons'
      )
    }
  })
}

# Run the application
shinyApp(ui = ui, server = server)
