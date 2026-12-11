
# Pandemic EOS Dashboard
#addResourcePath("www", file.path(getwd(), "www"))

# setwd("R:/Ryan_Lab/Jakob_M/Projects/PAND_EOS_Dash")

# Load in packages
library(shiny)
library(leaflet)
library(sf)
library(raster)
library(rnaturalearth)
library(rnaturalearthdata)
library(terra)
library(tidyverse) 
library(maps)
library(mapproj)
library(mapdata)
library(ggthemes)
library(maps)
library(ggplot2)
library(viridis)
library(viridisLite)
library(gridExtra)
library(ggspatial)
library(tigris)
library(ggpubr)
library(tidyterra)
library(paletteer)
library(classInt)
library(shinyWidgets)
library(rsconnect)
library(here)
library(treemap)
library(plotly)

# Load in global map and set projection to match points
world <- ne_countries(scale = "medium", returnclass = "sf")

world <- world %>% st_transform(4326)


# Load in locations
locations <- read_csv(here("EOS_locations.csv"), locale = locale(encoding = "UTF-8")) %>%
  mutate(across(where(is.character), ~iconv(., from = "UTF-8", to = "UTF-8", sub = "")))

locations <- locations %>% 
  filter(!is.na(Lat), !is.na(Long)) %>% 
  mutate(
    Long = as.numeric(gsub("[^0-9.-]", "", iconv(Long, "UTF-8", "ASCII", sub = ""))),
    Lat = as.numeric(gsub("[^0-9.-]", "", iconv(Lat, "UTF-8", "ASCII", sub = "")))
    )

locations <- locations %>% 
  mutate(
    lat_j = jitter(Lat, amount = 0.5),
    long_j = jitter(Long, amount = 0.5)
  )
  
locations %>% 
  filter(is.na(lat_j) | is.na(long_j) | !is.finite(lat_j) | !is.finite(long_j))

plot_data <- locations %>%
  filter(!is.na(lat_j), !is.na(long_j))

plot_data <- plot_data %>% 
  rename("date" = "Publication Date",
         "location" = "Location",
         "disease" = "Disease (target)",
         "disrep" = "DiseaseReport",
         "distype" = "Disease Type (airborne, waterborne, vectorborne)",
         "obj" = "Study Objective",
         "scale" = "Study Scale",
         "scalerep" = "ScaleReport",
         "sat" = "Satellites",
         "satrep" = "SatReport",
         "sensrep" = "SensReport",
         "resrep" = "ResReport",
        # "georep" = "GeophysReport",
         "terrep" = "TerraReport",
         "res" = "Spatial resolution",
         "rescat" = "ResCat",
        # "genvar" = "Geophysical Environmental Variables",
         "title" = "Title",
         "tervar" = "Terrestrial variables included?",
         "scale2" = "NewScale")

plot_data <- plot_data %>% 
  mutate(unique_id = row_number())

###### PICTURE PIPELINE CHANGE VARIABLE FOR EACH REPORTING FACTOR
var <- "disease"

counts <- plot_data %>% 
  dplyr::count(date, disease) %>% 
  arrange(desc(n))


jpeg("treemap_disease.jpeg", width = 1200, height = 800, quality = 100, res = 150)
treemap(counts,
        index = "disease",
        vSize = "n",
        type = "index",
        palette = turbo(nrow(counts)),
        title = "Diseases")
dev.off()

ggsave(
  filename = "piechart_disease.jpeg",
  plot = ggplot(counts, aes(x = "", y = n, fill = disease)) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    coord_polar("y", start = 0) +
    scale_fill_manual(values = turbo(length(unique(counts$disease))),
                      name = "disease") +
    labs(title = "Disease") +
    theme_void() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
          legend.position = "right"),
  width = 10, height = 8, dpi = 300, device = "jpeg"
)

ggsave(
  filename = "barchart_disease.jpeg",
  plot = ggplot(counts, aes(x = date, y = n, fill = disease)) +
    geom_bar(stat = "identity", color = "white", linewidth = 0.2) +
    scale_fill_manual(values = turbo(length(unique(counts$disease))),
                      name = "Disease") +
    scale_x_continuous(
      breaks = function(x) seq(floor(min(x)), ceiling(max(x)), by = )
    ) +
    labs(title = "Publications Per Year by Disease",
         x = "Year", y = "Number of Publications") +
    theme_classic() +
    theme(legend.title = element_blank())+
    theme(legend.position = "right"),
  width = 12, height = 8, dpi = 300, device = "jpeg"
)

#####

expand_var <- function(data, var) {
  data %>%
    mutate(selected_var = as.character(.data[[var]])) %>%
    mutate(selected_var = ifelse(
      is.na(selected_var) | trimws(selected_var) == "" | selected_var == "NA",
      "Not Reported", selected_var
    )) %>%
    mutate(split_var = strsplit(selected_var, ",\\s*")) %>%
    tidyr::unnest(split_var) %>%
    mutate(selected_var = trimws(split_var)) %>%
    mutate(selected_var = ifelse(
      is.na(selected_var) | trimws(selected_var) == "",
      "Not Reported", selected_var
    )) %>%
    select(-split_var)
}

ui <- navbarPage("Pandemic EOS Dashboard",
                 
                 header = tags$head(
                       tags$style(HTML("
                           #Make the sidebars look cleaner
                           .sidebar-header {
                             color: #2c3e50;
                             font-weight: bold;
                             margin-top: 20px;
                           }

                           # Style the main instructional text
                           .instruction_text {
                           font-size: 16px;
                           line-height: 1.6;
                           color: #444444;
                           background-color: #f9f9f9;
                           padding: 15px;
                           border-left: 5px solid #007bc2;
                           border-radius: 4px;
                           }

                           #Title text
                           .title-header {
                           text-align: center;
                           padding: 20px;
                           color: #2c3e50;
                           width: 100%;
                           }
                           
                           #hover_info {
                            margin-bottom: 10px;
                            padding: 10px 15px;
                            background-color: #f0f4f8;
                            border-left: 5px solid #007bc2;
                            border-radius: 4px;
                            font-size: 15px;
                            color: #2c3e50;
                            min-height: 40px;
                            }
                           "))
                                  ),
                 
                 
                 tabPanel(
                   "Map of Studies",
                   titlePanel(
                     HTML("<div style='text-align: center; font-size: 1.25em; font-weight: bold; '>Pandemic Prediction in the Space Age: Use of Earth Observation (EOS) Data</div>")
                     ),

                         sidebarLayout(
                           sidebarPanel(

                               div(
                               tags$b("Directions"),
                               tags$ul(
                                 tags$li("Click buttons below switch views"),
                                 tags$li("Click on the markers for details about each study"),
                                 tags$li("Studies in the same location are clustered together, so zoom in to click on each separately"),
                                 tags$li("Studies in the center orange circle are global or multinational"),
                                 tags$li("The Reporting Checklist shows which characteristics each study reported"),
                               )
                             ),
                            
                             br(),
                             
                             radioButtons(
                               inputId = "color_by",
                               label = "Color Markers By:",
                               choices = c(
                                 "Disease" = "disease",
                                 "Transmission Mode" = "distype",
                                 "Study Scale" = "scale2",
                                 "Satellite Mission" = "NewSat",
                                 "Sensor" = "Sensor",
                                 #"Spatial Resolution" = "rescat",
                                 "Year" = "date"
                               ),
                               selected = "disease"
                             ),

                             hr(),

                             uiOutput("hover_checklist"),
                             
                             hr(),
                             
                          #   uiOutput("total_stats")
                           ),
                           
                           
                  mainPanel(
                    leafletOutput("map", height = 700),
                    br(),
                    uiOutput("click_info")

                   )
                         ),
                                 ),
                  
                 tabPanel(
                   "Charts and Graphs",
                   titlePanel(
                     HTML("<div style='text-align: center; font-size: 1.25em; font-weight: bold; '></div>")
                   ),
                   
                   sidebarLayout(
                     sidebarPanel(
                       h4("Treemap and Pie Chart"),
                       p("Select a variable to view a treemap and pie chart of variable occurrence. Note that these are based on total occurrences of the detail across the studies explored."),
                       
                       radioButtons(
                         inputId = "treemap_var",
                         label = "Display Treemap and Pie Chart By:",
                         choices = c(
                           "Disease" = "disease",
                           "Transmission Mode" = "distype",
                           "Study Scale" = "scale2",
                           "Satellite Mission" = "sat",
                           "Sensor" = "Sensor",
                           "Spatial Resolution" = "rescat",
                           "Year" = "date"
                         ),
                         selected = "disease"
                       ),
                       
                     
                       div(
                         tags$p("Treemaps and pie charts show the relative proportions of reported variables in the literature review. Items that appear in larger boxes (treemap) or wedges (pie chart) were reported more often than others.")
                       ),
                       h4("Bar Chart"),
                       div(
                         tags$p("Each column shows the publications each year mentioning the variable selected. Keep scrolling down to see the bar chart.")
                       ),
                  ),
                     
                   mainPanel(
                     fluidRow(
                       column(
                         width = 10,
                         offset = 1,
                         plotOutput("tree_var", height = 800)),
                     ),
                   
                   
                    fluidRow(
                       style = "margin-top: 50px;",
                       column(
                         width = 10,
                         offset = 1,
                         plotOutput("pie_var", height = 800)),
                   ),
                  
                   fluidRow(
                     style = "margin-top: 50px;",
                     column(
                       width = 10, 
                       offset = 1, 
                       plotOutput("chart_year", height = 600))
                  
                 ),
                   ),
                 ),
                 ),

                 tabPanel(
                   "About",
                   titlePanel(
                     HTML("<div style='text-align: center; font-size: 1.25em; font-weight: bold; '>About the Study</div>")
                   ),
                   sidebarLayout(
                     sidebarPanel(
                       div(
                         tags$b("Pandemic Prediction in the Space Age: Use of Earth Observation System (EOS) Data")
                       ),
                       br(),
                       div(
                         tags$p("Sadie J. Ryan, Catherine A. Lippi, Jakob Meredith")
                       ),
                       br(),
                       div(
                         tags$p("Quantitative Disease Ecology & Conservation (QDEC) Lab Group, Department of Geography and Emerging Pathogens Institute, University of Florida, Gainesville, FL, USA")
                       ),
                       
                     ),
                     
                  mainPanel(
                    div(
                      tags$b("Plain Language Abstract")
                      ),
                       br(),
                       div(
                         tags$p("Understanding drivers of disease spread is fundamental to control and intervention. 
                         Disease outbreaks with broad regional or global impact – pandemics – are increasingly typified by 
                         zoonotic spillover and spread - processes driven by environmental and climatic factors. 
                         The appeal of using abundant and often freely accessible data collected via satellites, 
                         or Earth Observation System (EOS) data, to characterize those environmental and climate drivers of disease 
                         has driven a surge in modeling pandemics using these data. Developing key modeling pipelines and platforms 
                         provides an important part of the pandemic response toolkit, but identifying replicable applications is complicated 
                         by the lack of specificity about the data used, the platforms, resolutions, and availability. 
                         Moreover, as this represents the interface of disciplinary backgrounds of disease ecology, geohealth, epidemiology, 
                         and the geosciences, the literature spans a range of publication outlets with differing styles of presentation. 
                         We reviewed the available literature to assess the use of EOS in pandemic modeling, to explore what data are used, and 
                         for which pandemic scenarios, and how the methods portrayed the studies, with an eye to reproducibility and transfer 
                         to other systems. Our goal is to surface the potential for greater use of these resources, showcase existing studies, 
                         and to guide future studies towards greater utility.")
                       ),
                      br(),
                      div(
                         tags$b("Preprint: https://essopenarchive.org/doi/full/10.22541/essoar.15005880")
                       ),
                  ),
                     ),
                 ),
)
                 
                   

server <- function(input, output, session) {
  
  output$map <- renderLeaflet({
    color_by <- input$color_by
    n <- nrow(plot_data)
    
    map <- leaflet(options = leafletOptions(preferCanvas = FALSE)) %>%
      addTiles() %>%
      setView(lng = 0, lat = 30, zoom = 2)
    
    if (is.null(color_by) || color_by == "none" || n == 0) {
      return(
        map %>%
          addCircles(
            lng = 0,
            lat = 0,
            radius = 500000,
            color = "orange",
            weight = 10,
            fill = TRUE,
            fillOpacity = 0,
            stroke = TRUE,
            options = pathOptions(interactive = FALSE)
          ) %>% 
        addCircleMarkers(
          data = plot_data,
          lng = ~long_j,
          lat = ~lat_j,
          radius = 4,
          color = ~ifelse(SatMult == "Yes" | SensMult == "Yes", "white", "black"),
          weight = ~ifelse(SatMult == "Yes" | SensMult == "Yes", 2, 1),
          fillColor = "black", 
          fillOpacity = 0.8,
          stroke = TRUE,
          options = pathOptions(interactive = TRUE),
          layerId = ~as.character(unique_id),
          # layerId = ~paste0(lat_j, "_", long_j),
          label = lapply(paste0(
            "<b>Location:</b> ", plot_data$location, "<br>",
            "<b>Year:</b> ", plot_data$date, "<br>",
            "<b>Disease:</b> ", plot_data$disease, "<br>",
            "<b>Disease Type:</b>", plot_data$distype, "<br>",
            "<b>Satellite Mission:</b> ", plot_data$sat),
            HTML)
        )
      )
    }
    
    values <- plot_data[[color_by]]
    values[is.na(values) | trimws(values) == ""] <- "Not Reported"

    unique_vals <- unique(values)

    pal <- colorFactor(
      palette = turbo(length(unique_vals)),
      domain = unique_vals
    )

    legend_title <- switch(color_by,
                           "disease" = "Disease",
                           "distype" = "Transmission Mode",
                           "scale2" = "Study Scale",
                           "sat" = "Satellite Mission",
                           "Sensor" = "Sensor")
    map %>%
      addCircles(
        lng = 0,
        lat = 0,
        radius = 500000,
        color = "orange",
        weight = 10,
        fill = TRUE,
        fillOpacity = 0,
        stroke = TRUE,
        options = pathOptions(interactive = FALSE)
      ) %>% 
      addCircleMarkers(
        data = plot_data,
        lng = ~long_j,
        lat = ~lat_j,
        radius = 4,
        color = ~ifelse(SatMult == "Yes" | SensMult == "Yes", "black", "black"),
        weight = ~ifelse(SatMult == "Yes" | SensMult == "Yes", 3, 1),
        fillColor = ~pal(values), 
        fillOpacity = 0.8,
        stroke = TRUE,
        options = pathOptions(interactive = TRUE),
        layerId = ~as.character(unique_id),
        # layerId = ~paste0(lat_j, "_", long_j),
        label = lapply(paste0(
          "<b>Location:</b> ", plot_data$location, "<br>",
          "<b>Year:</b> ", plot_data$date, "<br>",
          "<b>Disease:</b> ", plot_data$disease, "<br>",
          "<b>Transmission Mode:</b>", plot_data$distype, "<br>",
          "<b>Satellite Mission:</b> ", plot_data$sat),
          HTML)
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = values,
        title = legend_title,
        opacity = 1
      )
  })
  
  hover_data <- reactiveVal(NULL)
  
  observeEvent(input$map_marker_mouseover, {
    event <- input$map_marker_mouseover
    print(paste("SHAPE mouseover fired, id:", event$id))
    # Establishing source of hover text data
    if(!is.null(event$id)) {
      check_data <- plot_data[plot_data$unique_id == as.integer(event$id), ]
      print(paste("rows matched:", nrow(check_data)))
      if(nrow(check_data) > 0) {
        
        hover_data(as.data.frame(check_data))
      }
    }
  })

   output$hover_checklist <- renderUI({
    data <- hover_data()
    no_data <- is.null(data) || !is.data.frame(data) || nrow(data) == 0
    
    fields <- list(
      list(label = "Study Scale Reported: ", col = "scalerep"),
      list(label = "Satellite Mission Reported: ", col = "satrep"),
      list(label = "Sensor Reported: ", col = "sensrep"),
      list(label = "Spatial Resolution Reported: ", col = "resrep")
    )
    
    rows <- lapply(fields, function(f) {
      value <- if (no_data) "-" else as.character(data[[f$col]])
      tags$tr(
        tags$td(style = "font-weight: bold; padding: 4px;", f$label),
        tags$td(style = "padding: 4px;", value)
      )
    })
    
    yes_count <- if (no_data) 0 else {
      sum(sapply(fields, function(f) {
        tolower(trimws(as.character(data[[f$col]]))) == "yes"
    }), na.rm = TRUE)
    }
    
    div(
      style = "margin-top: 10px;",
      h4("Details Reported", style = "color: #2c3e50; font-weight: bold;"),
      p(if (no_data) "Hover over a marker to see its checklist" else "\u00a0",
        style = "color: #888; font-size: 12px; margin: 0;"),
      tags$table(style = "width: 100%; font-size: 14px;", do.call(tagList, rows)),
      h2(
        paste0(yes_count, " / ", length(fields), " Details"),
        style = "text-align: center; color: #007bc2; font-weight: bold, margin-top: 15px;"
      )
    )
  })
  
  output$total_stats <- renderUI({
    total <- nrow(plot_data)
    
    fields <- list(
      list(label = "Scale Reported", col = "scalerep"),
      list(label = "Satellite Mission Reported", col = "satrep"),
      list(label = "Sensor Reported", col = "sensrep"),
      list(label = "Spatial Resolution Reported", col = "resrep"),
    )
    
    rows <- lapply(fields, function(f) {
      count <- sum(tolower(trimws(plot_data[[f$col]])) == "yes", na.rm = TRUE)
      pct <- round(100 * count / total, 1)
      tags$tr(
        tags$td(style = "font-weight: bold; padding: 4px;", f$label),
        tags$td(style = "padding: 4px;", paste0(count, " / ", total, " (", pct, "%)"))
      )
    })
    
    div(
      style = "margin-top: 10px;",
      h4("Overall Reporting Summary", style = "color: #2c3e50; font-weight: bold;"),
      tags$table(style = "width: 100%; font-size: 14px;", do.call(tagList, rows))
    )
  })
  
  
  
  output$chart_year <- renderPlot({
    var <- input$treemap_var
   
    ### ORIGINAL WORKING CODE
    if(var == "date") {
      ggplot(plot_data, aes(x = date)) +
        geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
        scale_x_continuous(breaks = function(x) seq(floor(min(x, na.rm = TRUE)),
                                                    ceiling(max(x, na.rm = TRUE)), by = 1)) +
        labs(title = "Studies Per Year",
             x = "Year", y = "Number of Publications") +
        theme_classic() +
        theme(
          axis.text.x = element_text(hjust = 1, size = 12),
          axis.title.x = element_text(size = 14),
          axis.title.y = element_text(size = 14),
          axis.text.y = element_text(size = 14),
          plot.title = element_text(hjust = 0.5, face = "bold", size = 20)
        )
    } else {

    label <- switch(var,
                    "sat" = "Satellite Mission",
                    "disease" = "Disease",
                    "scale2" = "Study Scale",
                    "Sensor" = "Sensor",
                    "distype" = "Transmission Mode",
                    "date" = "Year",
                    "rescat" = "Spatial Resolution")
    
    chart_data <- plot_data %>%
      dplyr::rename(selected_var = all_of(var)) %>%
      mutate(selected_var = ifelse(
        is.na(selected_var) | trimws (as.character(selected_var)) == "",
        "Not Reported", as.character(selected_var)
      )) %>%
      filter(!is.na(date)) %>%
      dplyr::count(date, selected_var)
    
    unique_vals <- unique(chart_data$selected_var)
    print(paste("unique vals:", length(unique_vals)))
    
    ggplot(chart_data, aes(x = date, y = n, fill = selected_var)) +
      geom_bar(stat = "identity", color = "white", linewidth = 0.2) +
      scale_fill_manual(values = turbo(length(unique_vals)), name = label) +
      # scale_x_continuous(
      #   breaks = function(x) seq(floor(min(x, na.rm = TRUE)), 
      #                            ceiling(max(x, na.rm = TRUE)), by = 1)
      #   ) +

      labs(
        title = paste( label, "reporting in publication(s) by year"),
        x = "Year",
        y = "Number of Publications"
      ) +
      theme_classic() +
      theme(
        axis.title.x = element_text(size = 15, face = "bold"),
        axis.text.x = element_text(hjust = 1, size = 12),
        axis.title.y = element_text(size = 15, face = "bold"),
        axis.text.y = element_text(size = 15),
        plot.title = element_text(hjust = 0.5, face = "bold", size = 20),
        axis.ticks = element_line(color = "black"),
        panel.grid.minor = element_blank(),
        legend.position = "right",
        legend.text = element_text(size = 12),
        legend.title = element_blank()

      )
    }
  })
  
      output$tree_var <- renderPlot({
      var <- input$treemap_var
      label <- switch(var,
                      "sat" = "Satellite Mission",
                      "disease" = "Disease",
                      "scale2" = "Study Scale",
                      "Sensor" = "Sensor",
                      "distype" = "Transmission Mode",
                      "date" = "Year",
                      "rescat" = "Spatial Resolution")
      
      counts <- plot_data %>% 
        expand_var(var) %>% 
        dplyr::count(selected_var) %>% 
        arrange(desc(n)) 
      
        treemap(counts,
              index = "selected_var",
              vSize = "n",
              type = "index",
              vColor = "selected_var",
              palette = turbo(nrow(counts)),
              title = paste(""),
         #    fontsize.title = 16,
              legend = FALSE)
    })
    
    output$pie_var <- renderPlot({
      var <- input$treemap_var
      label <- switch(var,
                      "sat" = "Satellite Mission",
                      "disease" = "Disease",
                      "scale2" = "Study Scale",
                      "Sensor" = "Sensor",
                      "distype" = "Transmission Mode",
                      "date" = "Year",
                      "rescat" = "Spatial Resolution")

        counts <- plot_data %>% 
        expand_var(var) %>% 
        dplyr::count(selected_var) %>% 
        arrange(desc(n))
      
      ggplot(counts, aes(x = "", y = n, fill = selected_var)) +
        geom_bar(stat = "identity", width = 1, color = "white") +
        coord_polar("y", start = 0) +
        scale_fill_manual(values = turbo(nrow(counts)), name = label) +
        labs(title = paste(label)) +
        theme_void() +
        theme(legend.title = element_blank())+
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
          legend.position = "right",
          legend.text = element_text(size = 12),
          )
    })
    
    output$binary_heatmap <- renderPlot({
      heatmap_data <- plot_data %>%
        select(title, disrep, scalerep, satrep, sensrep, resrep, georep, terrep) %>%
        mutate(across(-title, ~tolower(trimws(as.character(.))))) %>%
        mutate(across(-title, ~ifelse(. == "yes", 1, 0))) %>%
        pivot_longer(
          cols = -title,
          names_to = "variable",
          values_to = "reported"
        ) %>%
        mutate(
          variable = recode(variable,
                            "disrep" = "Disease",
                            "scalerep" = "Scale",
                            "satrep" = "Satellite Mission",
                            "sensrep" = "Sensor",
                            "resrep" = "Spatial Resolution"),

          reported = factor(reported, levels = c(0,1),
                            labels = c("Not Reported", "Reported")),
          short_title = ifelse(
            nchar(title) > 50,
            paste0(substr(title, 1, 50), "..."),
            title
          )
        )

      ggplot(heatmap_data, aes(x = variable, y = reorder(short_title, short_title), fill = reported)) +
        geom_tile(color = "white", linewidth = 0.3) +
        scale_fill_manual(
          values = c("Not Reported" = "#d4e6f1", "Reported" = "#1a5276"),
          name = ""
        ) +
        labs(
          title = "Reporting Criteria by Article",
          x = "Variable",
          y = NULL
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 35, hjust = 1, size = 11),
          axis.text.y = element_text(size = 9),
          plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
          legend.position = "top"
        )
    })
    
  
    
    observeEvent(input$map_marker_click, {
      click <- input$map_marker_click
      # print("click detected")
      # print(paste("lat:", click$lat, "lng:", click$lng))


      # Identify the row by matching the lat/long of the clicked marker
      row <- plot_data %>%
        filter(abs(lat_j - click$lat) < 0.01, abs(long_j - click$lng) < 0.01) %>%
        slice(1)
      print(paste("rows found:", nrow(row)))
      print(row)


        output$click_info <- renderUI({
          print("inside renderUI")

          tryCatch({

      
          div(
            style = "padding: 15px; background-color: #f9f9f9; border-radius: 8px; border: 1px solid #ddd;",
            h3(paste0(row$title)),
            tags$table(
              style = "width: 100%; font-size: 16px;",
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px; width: 200px;", "Location:"),
                tags$td(style = "padding: 5px;", row$location)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px; width: 200px;", "Year:"),
                tags$td(style = "padding: 5px;", row$date)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Disease:"),
                tags$td(style = "padding: 5px;", row$disease)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Transmission Mode:"),
                tags$td(style = "padding: 5px;", row$distype)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Satellites/Sensors Used:"),
                tags$td(style = "padding: 5px;", row$NewSat)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Spatial Resolution:"),
                tags$td(style = "padding: 5px;", row$res)
              ),
              # tags$tr(
              #   tags$td(style = "font-weight: bold; padding: 5px;", "Geophysical Environmental Variables:"),
              #   tags$td(style = "padding: 5px;", row$genvar)
              # ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Terrestrial Variables Included?"),
                tags$td(style = "padding: 5px;", row$tervar)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Study Scale:"),
                tags$td(style = "padding: 5px;", row$scale)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px;", "Study Objective:"),
                tags$td(style = "padding: 5px;", row$obj)
              ),
              tags$tr(
                tags$td(style = "font-weight: bold; padding: 5px; width: 200px;", "Source:"),
                tags$td(style = "padding: 5px;",
                        tags$a(href = row$DOI,
                               target = "_blank",
                               row$DOI)
                )
              )
            )
          )

        }, error = function(e) {
          div(
            style = "padding: 15px; background-color: #fff3cd; border-radius: 8px; border: 1px solid #ffc107;",
            h4("Could not load details for this marker."),
            p(paste("Error:", e$message))
          )
        })
    })
  })
}

shinyApp(ui, server)





