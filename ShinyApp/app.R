##install.packages("shiny")
##install.packages("shinydashboard")
##install.packages("shinydashboardPlus")
##install.packages("ggplot2")
##install.packages("dplyr")
##install.packages("sf")
##install.packages("leaflet")
##install.packages("leaflet.extras")

library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(ggplot2)
library(dplyr)
library(sf)
library(leaflet)
library(leaflet.extras)

# Data

district_data <- read.csv("../Data/All Data/district_data.csv") %>% 
  .[-1]

state_data <- read.csv("../Data/All Data/state_data.csv")

shp_data <- st_read("../Data/All Data/India-Districts-2011Census.shp")

shp_data <- merge(district_data, shp_data[,5:6], by.x = "District.Code", by.y = "censuscode") %>% 
  relocate(District.Code, .after = State) %>% arrange(State,District) %>% 
  st_as_sf()

attach(district_data)

factor_choices <- c("Population" = "Population", "Population Density" = "Population.Density", 
                    "Population Growth" = "Population.Growth", "Literacy" = "Literacy", 
                    "Male Literacy" = "Male.Literacy", "Female Literacy" = "Female.Literacy",
                    "Sex Ratio" = "Sex.Ratio", "Child Sex Ratio" = "Child.Sex.Ratio")

factor_choices2 <- c("Population" = "Population", "Population Density" = "Population_Density", 
                    "Population Growth" = "Population_Growth", "Literacy" = "Literacy", 
                    "Male Literacy" = "Male_Literacy", "Female Literacy" = "Female_Literacy",
                    "Sex Ratio" = "Sex_Ratio", "Child Sex Ratio" = "Child_Sex_Ratio")

  

ui <- dashboardPage( # Creating an interactive dashboard app
  skin = "blue", 
  
  dashboardHeader(
    title = tagList(icon("database"), "Census Data App")
    ),
  
  dashboardSidebar(
    sidebarMenu( # adding menu items
      
      menuItem("District Dashboard", tabName = "district_dashboard", icon = icon("th")),
      menuItem("Plots", tabName = "plots", icon = icon("bar-chart")),
      menuItem("Relations", tabName = "relations", icon = icon("reply")),
      menuItem("HeatMap", tabName = "map", icon = icon("map"))
      
    )
  ),
  
  dashboardBody(
    
    tabItems( # adding tab items
      
      tabItem("district_dashboard", 
              selectizeInput("State", label = "Select a State", choices = unique(district_data$State)),
              selectizeInput("District", label = "Select a District", choices = NULL),
              br(),
              
              fluidRow(
                valueBoxOutput("population"),
                valueBoxOutput("population_density"),
                valueBoxOutput("population_growth")
              ),
              br(),
              
              fluidRow(
                valueBoxOutput("literacy"),
                valueBoxOutput("male_literacy"),
                valueBoxOutput("female_literacy")
              ),
              br(),
              
              fluidRow(
                valueBoxOutput("sex_ratio"),
                valueBoxOutput("child_sex_ratio")
              )
      ),
      
      tabItem("plots",
              tabBox(width = 12,
                tabPanel("State Wise",
                      selectInput("fact", "Select a Parameter",
                                  choices = factor_choices2,
                                  selected = factor_choices2[6]),
                              
                              plotOutput("state_plot", height = "550px", width = "1200px")
                     ),
                
                tabPanel("District Wise",
                      fluidRow(
                        column(width = 6, selectInput("state", "Select a State",
                              choices = unique(district_data$State),
                              selected = unique(district_data$State)[1])),
                
                           column(width = 6, selectInput("factor", "Select a Parameter",
                              choices = factor_choices,
                              selected = factor_choices[1])),
                      ),  
                           
              
                           plotOutput("dist_Plot", height = "560px", width = "1200px")
                )
              )
             
      
      ),
      
      tabItem("relations",
              fluidRow(
                column(width = 4, selectInput("factor1", "Select parameter for x-axis",
                          choices = factor_choices,
                          selected = factor_choices[4])),
              
                column(width = 4, selectInput("factor2", "Select parameter for y-axis",
                          choices = factor_choices,
                          selected = factor_choices[3])),
              ),
              
              plotOutput("rel_plot", height = "615px", width = "800px")
        
      ),
      
      tabItem("map", 
              selectInput("parameter", "Select a parameter", 
                          choices = factor_choices,
                          selected = factor_choices[1]),
              
              leafletOutput("map", width = 1260, height = 620) 
      
      )
              
              
    )
  )
  
)


server <- function(input, output, session) {
  
  # Creating a dynamic drop down menu for Districts
  observeEvent(input$State, {
    districts <- district_data$District[district_data$State == input$State]
    updateSelectInput(session, "District", choices = districts)
  })
  
  # Value boxes for District Dashboard 
  
  output$population <- renderValueBox({
    valueBox(district_data[district_data$District == input$District, 4], 
             subtitle = "Population", icon = icon("users"), color = "red")
  })
  
  output$population_density <- renderValueBox({
    valueBox(paste0(district_data[district_data$District == input$District, 5], "/sqkm"), 
             subtitle = "Population Density", icon = icon("users"), color = "red")
  })
  
  output$population_growth <- renderValueBox({
    valueBox(paste0(district_data[district_data$District == input$District, 6], "%"), 
             subtitle = "Population Growth", icon = icon("line-chart"), color = "red")
  })
  
  output$literacy <- renderValueBox({
    valueBox(paste0(district_data[district_data$District == input$District, 7], "%"), 
             subtitle = "Literacy Rate", icon = icon("book"), color = "green")
  })
  
  output$male_literacy <- renderValueBox({
    valueBox(paste0(district_data[district_data$District == input$District, 8], "%"), 
             subtitle = "Male Literacy Rate", icon = icon("male"), color = "green")
  })
  
  output$female_literacy <- renderValueBox({
    valueBox(paste0(district_data[district_data$District == input$District, 9], "%"), 
             subtitle = "Female Literacy Rate", icon = icon("female"), color = "green")
  })
  
  output$sex_ratio <- renderValueBox({
    valueBox(district_data[district_data$District == input$District, 10], 
             subtitle = "Sex Ratio", icon = icon("users"), color = "purple")
  })
  
  output$child_sex_ratio <- renderValueBox({
    valueBox(district_data[district_data$District == input$District, 11], 
             subtitle = "Child Sex Ratio", icon = icon("children"), color = "purple")
  })
  
  
  ## Creating plots for second tab
  
  output$dist_Plot <- renderPlot({
    state_data <- district_data %>%
      filter(State == input$state) %>%
      arrange(desc(!!sym(input$factor)))  # Dynamically order by selected factor
    
    # Create the ordered bar plot district-wise for any particular state
    ggplot(state_data) +
      geom_bar(aes(x = reorder(District, !!sym(input$factor)), y = !!sym(input$factor)), 
               stat = "identity",fill="lightblue") + 
      coord_flip() + 
      geom_text(aes(x= District, y=!!sym(input$factor), label= !!sym(input$factor)), 
                               position = position_stack(vjust = 0.5), color = "black") +
      labs(x = "District", y = (names(factor_choices[factor_choices == input$factor])), 
           title = paste(names(factor_choices[factor_choices == input$factor]), 
                         "of Districts in", input$state)) +
      theme(plot.background = element_rect(color = "black", fill = NA, size = 0.5))
    
  })
  
  # Creating the ordered bar plot state-wise 
  output$state_plot <- renderPlot({
    ggplot(state_data, aes(x = reorder(State, !!sym(input$fact)), y = !!sym(input$fact))) +
      geom_bar(stat = "identity", fill = "lightblue") +
      coord_flip() +
      geom_text(aes(x = State, y=!!sym(input$fact), label= !!sym(input$fact)), 
                position = position_stack(vjust = 0.5), color = "black") +
      labs(x = "State", y = (names(factor_choices2[factor_choices2 == input$fact])), 
           title = paste("State-Wise", names(factor_choices2[factor_choices2 == input$fact]), 
                         "Plot")) +
      theme(plot.background = element_rect(color = "black", fill = NA, size = 0.5))
    
  })
  
  # Creating plot for third tab
  
  output$rel_plot <- renderPlot({
    # Create a scatter plot showing the relationship between two selected factors
    p<- ggplot(district_data, aes_string(x = input$factor1, y = input$factor2)) +
      geom_point(color = "blue", size = 3, alpha = 0.6) +
      geom_smooth(method = "lm", color = "red", se = TRUE) +  # Add linear regression line
      labs(x = names(factor_choices[factor_choices == input$factor1]), 
           y = names(factor_choices[factor_choices == input$factor2]), 
           title = paste("Relationship between", 
                         names(factor_choices[factor_choices == input$factor1]), 
                         "and", names(factor_choices[factor_choices == input$factor2]))) +
      theme(plot.background = element_rect(color = "black", fill = NA, size = 0.5))
    
    # zooming axes when factor selected is population or population density
    if(input$factor1== "Population.Density"){
      p<- p+xlim(0,1000)
    }
    if(input$factor2=="Population.Density"){
      p<- p+ylim(0,1000)
    }
    if(input$factor2=="Population"){
      p<- p+ylim(0,6e+06)
    }
    if(input$factor1=="Population"){
      p<- p+xlim(0,6e+06)
    }
    p 
  })
  
  # HeatMap 
  
  # Creating a reactive function to filter data
  clean_data <- reactive({
    shp_data %>% 
      filter(
        if(input$parameter == "Population.Density"){Population.Density < 1500}
        else if(input$parameter == "Sex.Ratio"){Sex.Ratio > 790}
        else{Population.Density > 0}
      )
  })
  
  # Plotting default heatmap
  def_parameter <- "Population"
  
  output$map <- renderLeaflet({
    
      # Palette for heatmap
      pal <- colorNumeric("Reds", domain = shp_data[[def_parameter]], na.color = "transparent")
      
      # Popup for heatmap
      popup <- reactive({
        line1 <- paste0(toupper(clean_data()$District), ", ", toupper(clean_data()$State))
        line2 <- paste0(names(factor_choices[factor_choices == def_parameter]), ": ", get(def_parameter))
        paste(line1, line2, sep = "<br/>")
      })
      
      # Plotting the leaflet map
      leaflet(shp_data, options = leafletOptions(zoomControl = F)) %>% 
      addProviderTiles(providers$OpenStreetMap.Mapnik) %>% 
      setView(lat = "22.512", lng = "80.329", zoom = 5) %>%
        
      addPolygons(fillColor = ~pal(get(def_parameter)), 
                  color = "black",                         
                  weight = 1,                              
                  fillOpacity = 0.7,                       
                  popup = ~popup()
      ) %>%
      addLegend("bottomright", pal = pal, values = shp_data[[def_parameter]],
                title = paste(def_parameter, "Heatmap"),
                opacity = 0.7)
  })
  
  # Making the heatmap reactive based on user input
  observe({
    parameter <- input$parameter
    
    # Palette for heatmap
    pal <- colorNumeric("Reds", domain = clean_data()[[parameter]], na.color = "transparent")
    
    # Popup for heatmap
    popup <- reactive({
      line1 <- paste0(toupper(clean_data()$District), ", ", toupper(clean_data()$State))
      line2 <- paste0(names(factor_choices[factor_choices == parameter]), ": ", get(parameter))
      paste(line1, line2, sep = "<br/>")
    })
    
    # Updating the leaflet map
    leafletProxy("map", data = clean_data()) %>%
      clearShapes() %>%  
      clearControls() %>% 
      addPolygons(fillColor = ~pal(get(parameter)),
                  color = "black",                         
                  weight = 1,                             
                  fillOpacity = 0.7,                       
                  popup = ~popup() 
      ) %>%
      addLegend("bottomright", pal = pal, values = clean_data()[[parameter]],
                title = paste(names(factor_choices[factor_choices == parameter]), "Heatmap"),
                opacity = 0.7)
  })
}

shinyApp(ui = ui, server = server)
