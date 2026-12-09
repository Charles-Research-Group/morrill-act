library(shiny)
library(bslib)
library(ggplot2)
library(readr)
library(dplyr)
library(tidyr)
library(plotly)
library(leaflet)
library(sf)
library(RColorBrewer)

source('helpers.R')

# ============================================================
# LOAD DATA
# ============================================================
all_data <- read_csv('data/Data_Analysis_combined.csv', show_col_types = FALSE)
res_shapes  <- readRDS('data/preprocessed/reservations.rds')
uni_shapes  <- readRDS('data/preprocessed/universities.rds')
uni_list <- read_csv('data/University_List.csv', show_col_types = FALSE)
uni_info <- read_csv('data/landgrabu-data/csvs/Universities.csv',
                     show_col_types = FALSE)
uni_data <- uni_shapes %>%
  mutate(Uni_Name = gsub('/', ' & ', Uni_Name)) %>%
  mutate(Value = ifelse(Uni_Name == 'unidentified', 'Unidentified', Uni_Name)) %>%
  left_join(uni_info %>% mutate(University = gsub('/', ' & ', University)),
            by = c('Uni_Name' = 'University')) %>%
  st_cast('POINT', warn = FALSE)

parcel_by_university_tribe <- readRDS('data/preprocessed/parcel_by_university_tribe.rds') %>%
  mutate(University.x = gsub('/', ' & ', University.x))

parcel_by_university <- readRDS('data/preprocessed/parcel_by_university.rds') %>%
  mutate(University.x = gsub('/', ' & ', University.x))

var_labels <- c(
  'Food Insecurity' = 'pct_change_Food_Insecurity_Rate_2018_P',
  'Child Food Insecurity' = 'pct_change_Child_Food_Insecurity_Rate_2018_P',
  'Cost Per Meal' = 'pct_change_Cost_Per_Meal_2018_P',
  'Budget Shortfall' = 'pct_change_Weighted_Annual_Food_Budget_Shortfall_2018_P',
  'Food Productivity' = 'pct_change_nccpi3all_P',
  'FP: Small Grains' = 'pct_change_nccpi3sg_P',
  'FP: Soybeans' = 'pct_change_nccpi3soy_P',
  'FP: Corn' = 'pct_change_nccpi3corn_P',
  'Temperature' = 'pct_change_temp_mean_ann_P',
  'Precipitation' = 'pct_change_precip_mean_ann_P'
)

# ============================================================
# UI LAYOUT
# ============================================================
ui <- page_sidebar(
  tags$head(tags$style(
    HTML(
      '
      .selectize-dropdown .option {
        color: black !important;
      }

      .selectize-dropdown .option:nth-child(odd),
      .selectize-dropdown .option:nth-child(odd):hover {
        background-color: #ffffff !important;
      }

      .selectize-dropdown .option:nth-child(even),
      .selectize-dropdown .option:nth-child(even):hover {
        background-color: #e6e6e6 !important;
      }
      '
    )
  )),
  sidebar = sidebar(
    id = 'sidebar',
    open = list(desktop = 'open', mobile = 'closed'),
    uiOutput('page_select_input')
  ),
  tabsetPanel(
  id = 'page',
  
  tabPanel('Home', div(
    style = 'margin: 20px; max-width: 1400px;',
    
    h2('Land-Grant Legacies: An Indigenous Food Systems Atlas'),
    
    # ---------------------------------------------------------
    # Historical Context
    # ---------------------------------------------------------
    
    h3('Historical Context'),
    
    p(
      'The Morrill Land-Grant Act of 1862 established a system of 
      higher education in the United States with a mission to expand 
      educational access and advance practical sciences, including 
      agriculture and engineering. However, the establishment of 
      these institutions came at a significant cost to Indigenous 
      Nations. Nearly 11 million acres of land, acquired through 
      the forced dispossession of Indigenous peoples, were distributed 
      to generate financial resources for 52 land-grant universities.'
    ),
    
    p(
      'In 2020, the ',
      tags$em('Land-Grab Universities'),
      ' investigation by High Country News documented the extensive 
      connections between Indigenous land dispossession and the 
      founding of these institutions. Their publicly available 
      dataset (',
      tags$a(
        href = 'https://www.landgrabu.org',
        target = '_blank',
        'landgrabu.org'
      ),
      ') connects individual parcels of land distributed through 
      the Morrill Act to the Indigenous Nations from whom they were 
      taken and the universities that financially benefited from them.'
    ),
    
    # ---------------------------------------------------------
    # About This Project
    # ---------------------------------------------------------
    
    h3('About This Project'),
    
    p(
      'Land-Grant Legacies builds upon the Land-Grab Universities 
      investigation by exploring the relationship between historical 
      land dispossession and contemporary Indigenous food systems. 
      This project extends the existing work in two key ways:'
    ),
    
    tags$ol(
      tags$li(
        strong('Connecting historic Indigenous Nations to present-day Tribal lands. '),
        'Historical land cession records are used to connect the 
        Indigenous Nations identified in the original Land-Grab 
        Universities dataset with their associated present-day 
        federally recognized Tribal lands.'
      ),
      
      tags$li(
        strong('Assessing the implications of land dispossession for contemporary food systems. '),
        'Contemporary food insecurity, agricultural productivity 
        potential, and climate data are integrated with historical 
        land records to investigate differences in food system and 
        environmental conditions between dispossessed lands and 
        present-day Tribal lands.'
      )
    ),
    
    p(
      'The resulting spatial analysis enables comparisons between 
      two categories of land:'
    ),
    
    tags$ul(
      tags$li(
        strong('Historic Tribal Lands: '),
        'Lands dispossessed from Indigenous Nations and subsequently 
        distributed through the Morrill Act of 1862, linked to their 
        associated present-day federally recognized Tribal lands.'
      ),
      
      tags$li(
        strong('Present-Day Tribal Lands: '),
        'Contemporary federally recognized Tribal lands, including 
        reservations and off-reservation trust lands, associated 
        with those same Indigenous Nations.'
      )
    ),
    
    p(
      'Both categories are evaluated using contemporary food system 
      and environmental datasets. The distinction between historic 
      and present-day lands refers to their historical relationship 
      with Indigenous Nations, rather than the time period of the data.'
    ),
    
    p(
      'This project aims to expand our understanding of the lasting 
      implications of land dispossession, support data accessibility 
      for Indigenous Nations, and inform conversations around the 
      responsibilities of land-grant institutions in advancing 
      Indigenous food sovereignty.'
    ),
    
    # ---------------------------------------------------------
    # Exploring the Atlas
    # ---------------------------------------------------------
    
    h3('Exploring the Atlas'),
    
    p(
      'This interactive atlas allows users to explore food system 
      and environmental conditions across Indigenous Nations affected 
      by the Morrill Act. Users can compare distributions of individual 
      food system indicators, investigate relationships between 
      indicators, explore results for individual Tribal Nations, 
      and visualize the spatial relationships between historic 
      Tribal lands, present-day Tribal lands, and land-grant universities.'
    ),
    
    # ---------------------------------------------------------
    # Understanding the Data
    # ---------------------------------------------------------
    
    h3('Understanding the Data'),
    
    p(
      'The atlas integrates publicly available datasets from Feeding 
      America’s ',
      tags$em('Map the Meal Gap'),
      ' (2018), the USDA Natural Resources Conservation Service’s 
      National Commodity Crop Productivity Index (2022), and the 
      Global Climate Monitor (1980–2020, at five-year intervals).'
    ),
    
    p(
      'The table below describes each variable and its original 
      unit of measurement. Visualizations throughout the atlas may 
      present these variables as absolute values, absolute differences, 
      or percentage changes to facilitate comparisons between 
      historic and present-day Tribal lands.'
    ),
    
    tags$style(HTML("
      #variable_unit_table table {
        width: 100%;
        table-layout: fixed;
      }
    
      #variable_unit_table th:nth-child(1),
      #variable_unit_table td:nth-child(1) {
        width: 23%;
      }
    
      #variable_unit_table th:nth-child(2),
      #variable_unit_table td:nth-child(2) {
        width: 65%;
      }
    
      #variable_unit_table th:nth-child(3),
      #variable_unit_table td:nth-child(3) {
        width: 12%;
        white-space: nowrap;
      }
    ")),    
    
    tableOutput('variable_unit_table'),
    
    # ---------------------------------------------------------
    # Data Limitations and Interpretation
    # ---------------------------------------------------------
    
    h3('Data Limitations and Interpretation'),
    
    p(
      'The datasets used in this atlas vary in spatial resolution 
      and are not necessarily representative of the specific 
      conditions or experiences of Indigenous communities. In 
      particular, food insecurity indicators are derived from 
      county-level estimates, which may encompass populations and 
      geographic areas extending well beyond Tribal boundaries. 
      Indicators such as total food budget shortfall are particularly 
      sensitive to these differences in spatial scale and population size.'
    ),
    
    p(
      'Indigenous food sovereignty extends well beyond the quantitative 
      indicators presented in this atlas. It encompasses the rights 
      of Indigenous peoples to define, govern, and sustain their own 
      food systems, including access to traditional foods, cultural 
      practices, relationships with land, and the intergenerational 
      transmission of knowledge. Many of these dimensions are not 
      captured by existing publicly available datasets.'
    ),
    
    p(
      'Comparisons between historic and present-day Tribal lands 
      are intended to illuminate differences in contemporary food 
      system and environmental conditions, rather than establish 
      causal relationships. Improvements in individual indicators, 
      such as greater agricultural productivity potential on 
      present-day Tribal lands, should not be interpreted as benefits 
      of land dispossession. The cultural, social, ecological, and 
      economic consequences of dispossession cannot be fully 
      represented through these quantitative comparisons.'
    )
    
  )),
    tabPanel(
      'Violin plots',
      tags$style(
        '
        @media (max-width: 768px) {
          #violin-wrap { width: 100% !important; }
        }
        '
      ),
      div(
        id = 'violin-wrap',
        style = 'width: 50%; padding: 20px;',
        p(
          'Explore the distribution of differences in food system and 
          environmental indicators between historic and present-day Tribal 
          lands. Each blue dot represents a Tribal Nation with historic 
          land parcels associated with the selected land-grant institution(s). 
          The table below reports the mean and median changes for each 
          indicator across the selected Tribal Nations.The red diamond indicates 
          the mean, and the horizontal red line indicates no difference between 
          historic and present-day lands.'
        ),
        plotlyOutput('violin_plot', width = '100%', height = '60vh')
      ),
      div(style = 'overflow-x: auto;', tableOutput('violin_plot_table'))
    ),
    tabPanel(
      'Scatterplots',
      div(
        style = 'padding: 20px;',
        p(
          'Explore relationships between differences in food insecurity, 
          agricultural productivity potential, temperature, and precipitation 
          across historic and present-day Tribal lands. Each circle represents 
          a Tribal Nation, with its size reflecting the acreage of historic 
          land parcels associated with the selected land-grant institution(s). 
          Hover over a circle to view individual Tribal Nation results and 
          associated acreage.'
        ),
        plotlyOutput('prod_sec_scatterplot', width = '100%', height = '40vh'),
        plotlyOutput(
          'temp_precip_scatterplot',
          width = '100%',
          height = '40vh'
        )
      )
    ),
    tabPanel(title = 'Seasonal Climate', value = 'By tribe', div(
      style = 'padding: 20px;',
      p(
        'Explore monthly temperature and precipitation profiles for 
        individual Tribal Nations, with 95% confidence intervals 
        illustrating variability in the estimates. Select a Tribal Nation 
        to compare seasonal climate conditions between historic and 
        present-day lands, where available. Present-day climate profiles 
        are also available for Tribal Nations without historic land 
        parcels associated with the Morrill Act.'
      ),
      plotlyOutput(
        'plot_temp_precip_for_tribe_gg',
        width = '100%',
        height = '80vh'
      ),
      div(style = 'overflow-x: auto;', tableOutput('tribe_summary_table'))
    )),
    tabPanel('Map', div(
      style = 'padding: 20px;',
      p(
        'We have chosen to omit the option to view all parcels for efficiency reasons, but'
        ,
        a('landgrabu.org', href = 'https://landgrabu.org', target = '_blank')
        ,
        'provides this option.'
      ),
      leafletOutput('map', width = '100%', height = '65vh')
    ))
  )
)

# ============================================================
# SERVER LOGIC
# ============================================================
server <- function(input, output, session) {
  output$page_select_input <- renderUI({
    switch(
      input$page,
      'Home' = tagList(
        selectInput('uni', 'University', choices = uni_list$Universities),
        selectInput('tribe', 'Tribe', choices = c('All Tribes', sort(
          unique(all_data$Tribe)
        ))),
        selectInput('var', 'Variable', choices = var_labels)
      ),
      'Violin plots' = tagList(
        selectInput('uni', 'University', choices = uni_list$Universities),
        selectInput('var', 'Variable', choices = var_labels)
      ),
      'Scatterplots' = tagList(
        selectInput('uni', 'University', choices = uni_list$Universities),
      ),
      'By tribe' = tagList(selectInput('tribe', 'Tribe', choices = sort(
        unique(all_data$Tribe)
      ))),
      'Map' = tagList(
        selectInput('uni', 'University', choices = uni_list$Universities),
        selectInput('tribe', 'Tribe', choices = c('All Tribes', sort(
          unique(all_data$Tribe)
        ))),
        selectInput('var', 'Variable', choices = var_labels)
      ),
      NULL
    )
  })
  
  selected_data <- reactive({
    req(input$uni)
    if (input$uni == 'All 1862 Land Grant Institutions') {
      filter_data(all_data)
    } else {
      file_path <- paste0('data/university-data/Data_Analysis_',
                          input$uni,
                          '.csv')
      filter_data(read_csv(file_path, show_col_types = FALSE))
    }
  })
  
  selected_uni_data <- reactive({
    req(input$uni, input$tribe)
    filtered_uni <- uni_data
    
    if (input$uni != 'All 1862 Land Grant Institutions') {
      uni_names <- strsplit(input$uni, ' & ')[[1]]
      filtered_uni <- filtered_uni %>%
        filter(Uni_Name %in% uni_names)
    }
    
    if (input$tribe != 'All Tribes') {
      valid_unis <- parcel_by_university_tribe %>%
        filter(Present_Day_Tribes == input$tribe) %>%
        pull(University.x) %>%
        unique() %>%
        strsplit(' & ') %>%
        unlist()
      
      filtered_uni <- filtered_uni %>%
        filter(Uni_Name %in% valid_unis)
    }
    
    filtered_uni
  })
  
  selected_res_shapes <- reactive({
    req(input$tribe)
    
    if (input$tribe == 'All Tribes') {
      res_shapes
    } else {
      res_shapes %>%
        filter(TRIBE_NAME == input$tribe)
    }
  })
  
  selected_parcel_data <- reactive({
    req(input$uni, input$tribe)
    
    result <- if (input$uni == 'All 1862 Land Grant Institutions' &&
                  input$tribe == 'All Tribes') {
      st_sf(geometry = st_sfc(), crs = 4326)
    } else if (input$uni == 'All 1862 Land Grant Institutions') {
      parcel_by_university_tribe %>%
        mutate(University.x = gsub('/', ' & ', University.x)) %>%
        filter(Present_Day_Tribes == input$tribe)
    } else if (input$tribe == 'All Tribes') {
      parcel_by_university %>%
        mutate(University.x = gsub('/', ' & ', University.x)) %>%
        filter(University.x == input$uni)
    } else {
      parcel_by_university_tribe %>%
        mutate(University.x = gsub('/', ' & ', University.x)) %>%
        filter(University.x == input$uni,
               Present_Day_Tribes == input$tribe)
    }
    
    st_transform(result, 4326)
  })
  
  # ============================================================
  # PLOTS
  # ============================================================
  output$variable_unit_table <- renderTable({
      data.frame(
        Variable = c(
          'Food Insecurity',
          'Child Food Insecurity',
          'Cost Per Meal',
          'Budget Shortfall',
          'Food Productivity',
          'FP: Small Grains',
          'FP: Soybeans',
          'FP: Corn',
          'Temperature',
          'Precipitation'
        ),
        Description = c(
          'Estimated percentage of the population experiencing food insecurity.',
          'Estimated percentage of children experiencing food insecurity.',
          'Estimated average cost of a meal at the county level.',
          'Estimated total annual food budget shortfall among food-insecure individuals within a county.',
          'Relative soil productivity potential for commodity crop production, as measured by the National Commodity Crop Productivity Index (NCCPI).',
          'Relative soil productivity potential for small grain production.',
          'Relative soil productivity potential for soybean production.',
          'Relative soil productivity potential for corn production.',
          'Average monthly air temperature.',
          'Total monthly precipitation.'
        ),
        Unit = c(
          '%',
          '%',
          'USD/meal',
          'USD/year',
          'Index (0–1)',
          'Index (0–1)',
          'Index (0–1)',
          'Index (0–1)',
          '°C',
          'mm'
        )
      )
    }, 
    striped = TRUE,
    bordered = FALSE,
    hover = TRUE,
    spacing = 's',
    width = '100%',
    align = 'lll'
  )
  
  output$violin_plot <- renderPlotly({
    req(input$var)
    violin_plot(selected_data(), input$var)
  })
  
  output$violin_plot_table <- renderTable({
    violin_plot_summary(selected_data(), var_labels)
  })
  
  output$prod_sec_scatterplot <- renderPlotly({
    prod_sec_scatterplot(selected_data())
  })
  
  output$temp_precip_scatterplot <- renderPlotly({
    temp_precip_scatterplot(selected_data())
  })
  
  output$plot_temp_precip_for_tribe_gg <- renderPlotly({
    req(input$tribe)
    
    if (input$tribe == 'All Tribes') {
      return(NULL)
    }
    
    plot_temp_precip_for_tribe_gg(all_data, input$tribe)
  })
  
  output$tribe_summary_table <- renderTable({
    req(input$tribe)
    tribe_summary(all_data, input$tribe, var_labels)
  })
  
  output$map <- renderLeaflet({
    req(input$var)
    map(
      selected_data(),
      selected_uni_data(),
      selected_parcel_data(),
      selected_res_shapes(),
      input$var,
      input$tribe,
      input$uni,
      var_labels
    )
  })
}

# ============================================================
# RUN APP
# ============================================================
shinyApp(ui = ui, server = server)
