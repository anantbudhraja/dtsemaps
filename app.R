# ==============================================================================
# R Shiny App: Interactive Map from CSV Upload
#
# Description:
# This script creates a Shiny web application that allows users to:
# 1. Upload a CSV file containing place names and geographic coordinates.
# 2. Preview the first 10 rows of the uploaded dataset.
# 3. Dynamically select which columns correspond to place name, latitude, 
#    and longitude from dropdown menus.
# 4. View the locations plotted on an interactive Leaflet map.
# 5. Hover over a map marker to see the place name as a tooltip.
# 6. Select multiple variables to display in the marker's tooltip.
# 7. Click on two markers to calculate the geodesic distance between them.
#
# The script also checks for and installs any missing required packages.
# ==============================================================================

# --- 1. Package Management ---
# List of required packages
required_packages <- c("shiny", "leaflet", "DT", "htmltools", "geosphere")

# Check if packages are installed, install if missing
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "http://cran.us.r-project.org")
    library(pkg, character.only = TRUE)
  }
}


# --- 2. User Interface (UI) ---
ui <- fluidPage(
  
  # App title
  titlePanel("CSV to Leaflet Map Visualizer"),
  
  # Sidebar layout with input and output definitions
  sidebarLayout(
    
    # Sidebar panel for user inputs
    sidebarPanel(
      # Input: CSV file upload
      fileInput("file_upload", "Upload CSV File",
                accept = c(
                  "text/csv",
                  "text/comma-separated-values,text/plain",
                  ".csv")
      ),
      
      # Horizontal line for separation
      tags$hr(),
      
      # Help text for the dropdowns
      helpText("Select the correct columns from your data."),
      
      # Dynamic UI for column selection (generated on the server side)
      uiOutput("place_col_selector"),
      uiOutput("lat_col_selector"),
      uiOutput("lon_col_selector"),
      uiOutput("tooltip_vars_selector"),
      
      # Horizontal line for separation
      tags$hr(),
      
      # UI for distance calculation
      helpText("Click two points on the map to measure distance."),
      actionButton("clear_distance", "Clear Distance Selection"),
      
    ),
    
    # Main panel for displaying outputs
    mainPanel(
      # Output: Tabset for Map and Data
      tabsetPanel(
        type = "tabs",
        tabPanel("Map", 
                 leafletOutput("map", height = "600px"),
                 h4(textOutput("distance_output")) # To display distance calculation result
        ),
        tabPanel("Data", DT::dataTableOutput("data_table"))
      )
    )
  )
)


# --- 3. Server Logic ---
server <- function(input, output, session) {
  
  # Reactive expression to read the uploaded CSV file
  uploaded_data <- reactive({
    req(input$file_upload)
    tryCatch({
      df <- read.csv(input$file_upload$datapath, stringsAsFactors = FALSE)
      return(df)
    }, error = function(e) {
      stop(safeError(e))
    })
  })
  
  # Reactive values for storing clicked points for distance calculation
  dist_calc <- reactiveValues(points = list())
  
  # --- Dynamic UI for Column Selection ---
  output$place_col_selector <- renderUI({
    df <- uploaded_data()
    if (is.null(df) || ncol(df) == 0) return(NULL)
    selectInput("place_col", "Select Place Name Column", names(df), selected = names(df)[1])
  })
  
  output$lat_col_selector <- renderUI({
    df <- uploaded_data()
    if (is.null(df) || ncol(df) < 2) return(NULL)
    lat_guess <- names(df)[grep("^(lat|latitude)$", names(df), ignore.case = TRUE)][1]
    if (is.na(lat_guess)) lat_guess <- names(df)[2]
    selectInput("lat_col", "Select Latitude Column", names(df), selected = lat_guess)
  })
  
  output$lon_col_selector <- renderUI({
    df <- uploaded_data()
    if (is.null(df) || ncol(df) < 3) return(NULL)
    lon_guess <- names(df)[grep("^(lon|long|longitude)$", names(df), ignore.case = TRUE)][1]
    if (is.na(lon_guess)) lon_guess <- names(df)[3]
    selectInput("lon_col", "Select Longitude Column", names(df), selected = lon_guess)
  })
  
  output$tooltip_vars_selector <- renderUI({
    df <- uploaded_data()
    if(is.null(df)) return(NULL)
    selectizeInput("tooltip_vars", "Select Additional Tooltip Variables",
                   choices = names(df), multiple = TRUE)
  })
  
  # --- Outputs ---
  output$data_table <- DT::renderDataTable({
    DT::datatable(head(uploaded_data(), 10), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$map <- renderLeaflet({
    req(uploaded_data(), input$lat_col, input$lon_col, input$place_col)
    df <- uploaded_data()
    req(input$lat_col %in% names(df), input$lon_col %in% names(df), input$place_col %in% names(df))
    
    map_data <- df
    map_data$lat_clean <- as.numeric(map_data[[input$lat_col]])
    map_data$lon_clean <- as.numeric(map_data[[input$lon_col]])
    map_data <- map_data[!is.na(map_data$lat_clean) & !is.na(map_data$lon_clean), ]
    
    tooltip_content <- apply(map_data, 1, function(row) {
      place_label <- paste0("<b>", htmlEscape(row[[input$place_col]]), "</b>")
      extra_labels <- c()
      if (!is.null(input$tooltip_vars) && length(input$tooltip_vars) > 0) {
        for (var in input$tooltip_vars) {
          if (var %in% names(row)) {
            extra_labels <- c(extra_labels, paste(htmlEscape(var), htmlEscape(row[[var]]), sep = ": "))
          }
        }
      }
      final_label <- paste(c(place_label, extra_labels), collapse = "<br>")
      return(final_label)
    })
    
    leaflet(data = map_data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addMarkers(
        lng = ~lon_clean, 
        lat = ~lat_clean,
        label = lapply(tooltip_content, HTML),
        layerId = ~seq_len(nrow(map_data)) # Assign a unique ID to each marker
      )
  })
  
  # --- Event Observers for Distance Calculation ---
  
  # Observer for marker clicks
  observeEvent(input$map_marker_click, {
    click_info <- input$map_marker_click
    new_point <- c(click_info$lng, click_info$lat)
    
    # Add the new point to our list
    dist_calc$points <- c(dist_calc$points, list(new_point))
    
    # If two points have been clicked, calculate and display distance
    if (length(dist_calc$points) == 2) {
      p1 <- dist_calc$points[[1]]
      p2 <- dist_calc$points[[2]]
      
      # Calculate distance using geosphere
      distance_m <- distHaversine(p1, p2)
      distance_km <- round(distance_m / 1000, 2)
      
      # Update the output text
      output$distance_output <- renderText({
        paste("Distance: ", distance_km, "km")
      })
      
      # Reset for the next calculation
      dist_calc$points <- list()
    } else {
      # If only one point is clicked, prompt for the second
      output$distance_output <- renderText({
        "First point selected. Click a second marker to calculate the distance."
      })
    }
  })
  
  # Observer for the 'Clear' button
  observeEvent(input$clear_distance, {
    dist_calc$points <- list()
    output$distance_output <- renderText({""}) # Clear the text output
  })
}


# --- 4. Run the Application ---
shinyApp(ui = ui, server = server)

