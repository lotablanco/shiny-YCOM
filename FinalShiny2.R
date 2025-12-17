# Title: National,State, and County Analysis
# Description: Here we look at the percentage of Americans that agree on certain climate-centered questions.
# Author: Carlota Blanco

# =======================================================
# Packages (you can use other packages if you want)
# =======================================================
library(shiny)
library(tidyverse)  # data wrangling and graphics
library(maps)       # includes map of USA counties
library(leaflet)    # web interactive maps
library(plotly)     # web interactive graphics
library(sf)        # provides classes and functions for vector data
library(ggiraph)
library(usmap)
library(rnaturalearth) # provides data sets of maps (vector data)
library(tigris) # to load in cbsas

# =======================================================
# Import data
# =======================================================

#this has the majority of the data we analyze
climate <- read_csv("YCOM_2024.csv")

# this is what has our city coordinates so they show up in the correct spots of the map
cities_coords <- read_csv("cities_coords.csv")

# this tells us the variables we have available to look at from the data, and their full description
meta <- read_csv("Metadata.csv")

# this matches the short description and the group to each variable
statements <- read_csv("yale_climate_statements.csv")


# =======================================================
# Prepare variables and map data
# =======================================================
# this creates a map with state boundaries 
us_state_map <- us_map(regions = "states")

# this creates a map with county boundaries 
us_county_map <- us_map(regions = "counties")

# these are the colors we will use, in the correct order
# we got these colors by using the inspect tool on the official website
color_scheme = c(
  "#061B57",
  "#132C69",
  "#203F79",
  "#32528C",
  "#46679E",
  "#5F7FB0",
  "#7999C1",
  "#98B2D3",
  "#B9CFE5",
  "#DFEBF7",
  "#FFEB9E",
  "#FCD885",
  "#FCC36C",
  "#FCA752",
  "#FC8B39",
  "#DB5918",
  "#CF001F",
  "#A00030",
  "#78003E",
  "#4C004A")

# this is for our first widget, so that the user sees the description of each variable when selecting a choice
# here we first define question_choices
question_choices <- statements$Variable

# here we give each question choice a name, which is their description and will show up in the shiny widget
names(question_choices) <- statements$Description

# this is for the legend: it assigns the ranges of each color
# the ranges represent intervals of agreement rates
# Bin ranges for national map colors
values = c(0,5,10,15,20,25,30,35,40,45,50,55,60,65,70,75,80,85,90,95,100)
left  = c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45,50, 55, 60, 65, 70, 75, 80, 85, 90, 95)
right = c(5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95, 100)

# the metro area specific variables
# we need to convert to the coordinate system we use.
cbsas <- core_based_statistical_areas(cb = TRUE, year = 2023) 
cbsas <- st_transform(cbsas, crs = 2163)

# here we create a new column that assigns a state (abbr) to each row
cbsas <- cbsas |>
  mutate(state_abbr = str_extract(NAME, "[:upper:]{2}$")) |>
  mutate(NAME_new = str_replace_all(NAME,"'"," "))

#below we create a new column in cbsas that has full state names. We need to create a new column because our shiny widget uses full names.
#here we create a vector that is the full state names
state.name2 = state.name

#next we give each full written state an assigned name, which are the state abbreviations
names(state.name2) <- state.abb

#this creates a new vector. we look inside state.name2 and pull out the elements whose names (state abbreviations) match the values in  cbsas$state_abb
cbsas$state_name = state.name2[cbsas$state_abb]


# UI stands for user interface
# this controls what the app looks like

# =======================================================
# Define UI for the application
# =======================================================

ui <- fluidPage(
  
  #here we have the title of our shinyapp 
  titlePanel("Yale Climate Opinons Map 2024"),
  # -------------------------------------------------------
  # Input widgets 
  # -------------------------------------------------------
  fluidRow(
    
    # ---------------------------------------------
    # shared input widgets for all tabs
    # ---------------------------------------------
    #below we make a widget for selecting the question
    #this is based on the variables column in our statements csv
    column(
      width = 3,
      selectInput(
        inputId = "questions",
        label = "Select question",
        choices = question_choices,
        selected = "affectweather"
      )
    ),
    
    # ---------------------------------------------
    #  input widgets for State and County Area tabs
    # --------------------------------------------- 
    #here is the widget for selecting a specific state to look at
    #this includes Hawaii and Alaska
    column(
      width = 3,
      conditionalPanel(
        condition = "input.tabselected == 2 || input.tabselected == 3",
        selectInput(
          inputId = "state_name",
          label = "Select a State",
          choices = c("All States", state.name),
          selected = "All States"
        )
      )
    ),
    
    # ---------------------------------------------
    #  input widgets for Metro Area tabs
    # ---------------------------------------------
    #here is the widget for selecting a specific state to look at
    #this DOES NOT include Hawaii and Alaska
    column(
      width = 4,
      conditionalPanel(
        condition = "input.tabselected == 4",
        selectInput(
          inputId = "state_name_metro",
          label = "Select a State",
          choices = c("All States", state.name[state.name != "Alaska" & state.name != "Hawaii"]),
          selected = "All States"
        )
      )
    )
  ),
  
  #next we determine what our tabs will look like, and give them titles
  #we have four tabs
  
  fluidRow(
    column(
      width = 12,
      tabsetPanel(
        type = "tabs",
        id = "tabselected",
        tabPanel(
          title = "National",
          value = 1,
          girafeOutput("nationalMap", height = 700)
        ),
        tabPanel(
          title = "States",
          value = 2,
          girafeOutput("stateMap", height = 700)
        ),
        tabPanel(
          title = "Counties",
          value = 3,
          girafeOutput("countyMap", height = 700)
        ),
        tabPanel(
          title = "Metro Areas (Contiguos US)",
          value = 4,
          girafeOutput("metroMap", height = 700)
        )
      ),
      #we use hr() to have a faint gray line dividing our graphics
      hr(),
      # Barplot at US level
      
      #girafeOutput("barplotPercent", height = 200, width = 800),
      plotlyOutput("barplotPercent", height = 200),
      
      # Barplot at state level
      conditionalPanel(
        condition = "input.tabselected == 2",
        hr(),
        girafeOutput("stateBarplot"))
      
    ) # closes column
  )
)

# =======================================================
# Define server logic
# =======================================================
server <- function(input, output) {
  
  # this is for the titles of our graphs
  # we create a vector called description
  # we get the descriptions from meta csv for the full descriptions
  description <- reactive({
    meta |>
      filter(variable == input$questions) |>
      pull(variable_description)
    
  })
  
  
  # -----------------------------------------------
  # TAB 1: National-level map
  # -----------------------------------------------
  national_average <- reactive({
    
    #we filter climate csv to only look at US level agreement rates
    #we take out the first four columns of climate csv to only get data for each question (the rest of the columns)
    climate |>
      filter(GeoType == "national") |>
      select(-GeoID, -GeoName, -GeoType, -population) |>
      pull(input$questions)
  })
  
  #we have our range with left (min) and right (max) values for every interval
  #we use which() to find what interval national average is in
  range_index <- reactive({
    which((national_average() > left) & (national_average() <= right))
  })
  
  output$nationalMap <- renderGirafe({
    
    gg1_national <- ggplot(us_state_map) +
      
      #we fill the color of the map depending on the national average value
      geom_sf_interactive(aes(fill = round(national_average()))) +
     
      #this is to create our legend
       scale_fill_stepsn(
        breaks = seq(0, 100, by = 5),
        limits = c(0, 100),
        #we create the colors of our legend at the start
        colors = color_scheme,
        #this is the titles of the legend
        labels = paste0(seq(0, 100, by = 5), "%"),
        #we use "" to have an empty space as the title
        name = ""
      ) + 
      #geom_text and geom_point are to display our city coordinates
      geom_text(
        data = cities_coords,
        #we add 60,000 to y-coordinate to have cities text about the city point
        aes(x = x, y = y + 60000, label = city),
        size = 2,
        color = "black"
      ) +
      geom_point(
        data = cities_coords,
        aes(x = x, y = y),
        size = 1, color = "black"
      ) +
      #we use annotate() to add a title onto the graph
      annotate(
        "text",
        #we determine the place of the title with coordinates
        x = 100000, y = -800000,
        #the size of the title
        size = 8,
        #the title changes based on the national average for each question
        label = paste0("National Average: ", round(national_average()), "%"),
        #color and font of the title below
        color = "black"#,
        #family = "sans"
      ) +
      #we determine the title of the graph using labs()
      #description vector we created above with the long descriptions of each question
      #we add national average to the title
      labs(
        title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
        y = " "
      ) +
      #use this theme to take out the axis
      theme_void() + 
      #change the size of the legend size and text
      theme(legend.key.height = unit(2.5, "lines"),
            legend.text = element_text(size = 6)) +
      coord_sf()
    
    gg <- girafe(ggobj = gg1_national)
    gg <- girafe_options(x = gg,
                         opts_hover(css = "fill:#777777;stroke:black;"))
    gg
    
  })
  
  # -----------------------------------------------
  # TAB 2: State-level map
  # -----------------------------------------------
  
  usa_question_states <- reactive({
    #we filter GeoType to only look at state level data
    question_states <- climate |>
      select(GeoType, GeoID, GeoName, input$questions) |>
      filter(GeoType == "state")
    
    left_join(us_state_map, question_states, by = c("fips" = "GeoID"))
  })
  
  
  output$stateMap <- renderGirafe({
    
    
    if(input$state_name == "All States"){
      
      gg1_states <- ggplot(usa_question_states()) +
        geom_sf_interactive(
          color = "black",
          linewidth = 0.1,
          aes(
            fill = round(.data[[input$questions]]),
            tooltip = paste0(full, ", ", round(.data[[input$questions]]), "%"),
            data_id = full
          )
        ) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        geom_point(
          data = cities_coords,
          aes(x = x, y = y),
          size = 1, color = "black"
        ) +
        geom_text(
          data = cities_coords,
          aes(x = x, y = y + 60000, label = city),
          size = 2, color = "black"
        ) +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg2 <- girafe(ggobj = gg1_states)
      gg2 <- girafe_options(x = gg2,
                            opts_hover(css = "stroke:black;stroke-width:0.2em;"))
      gg2
      
    }else{
      
      usa_question_choose_states  <- reactive({
        usa_question_states() |>
          filter(full == input$state_name)
      })
      
      cities_coords_filtered <- reactive({
        cities_coords |>
          filter(state == input$state_name)
        
      })
      
      gg4 = ggplot(usa_question_choose_states()) +
        geom_sf_interactive(color = "darkgray",
                            linewidth = 0.1,
                            aes(
                              fill = round(.data[[input$questions]]),
                              tooltip = paste0(full, ", ", round(.data[[input$questions]]), "%"),
                              data_id = full
                            )) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        geom_point(data = cities_coords_filtered(),
                   aes(x = x, y = y),
                   size = 1,
                   color = "black") +
        geom_text(data = cities_coords_filtered(),
                  aes(x = x, y = y + 60000, label = city),
                  size = 3,
                  color = "black") +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2.5, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg4 <- girafe(ggobj = gg4)
      gg4 <- girafe_options(x = gg4,
                            opts_hover(css = "stroke:black;stroke-width:0.2em;"))
      gg4
    }
    
  })
  
  
  # -----------------------------------------------
  # TAB 3: County-level map , can select state
  # -----------------------------------------------
  
  output$countyMap <- renderGirafe({
    
    # make reactive variables
    usa_question_counties <- reactive({
      question_counties <- climate |>
        select(GeoType, GeoID, GeoName, input$questions) |>
        filter(GeoType == "county")
      
      left_join(us_county_map, question_counties, by = c("fips" = "GeoID"))
    })
    
    if(input$state_name == "All States"){
      
      # county-level map
      # make plot
      gg1_counties = ggplot(usa_question_counties()) +
        geom_sf_interactive(color = "darkgray",
                            linewidth = 0.05,
                            aes(fill = round(.data[[input$questions]]),
                                tooltip = paste0(str_replace_all(county, "'", " "),": ", round(.data[[input$questions]]), "%"),
                                data_id = paste0(str_replace_all(county, "'", " "), ", ", abbr))) +
        geom_sf(data = us_state_map,
                color = "black",
                fill = "pink",
                alpha = 0) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        geom_point(data = cities_coords,
                   aes(x = x, y = y),
                   size = 1,
                   color = "black") +
        geom_text(data = cities_coords,
                  aes(x = x, y = y + 60000, label = city),
                  size = 2,
                  color = "black") +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2.5, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg3 <- girafe(ggobj = gg1_counties)
      gg3 <- girafe_options(x = gg3,
                            opts_hover(css = "stroke:black;stroke-width:0.1em;"))
      gg3
      
    }else{
      
      usa_question_counties_choose_states  <- reactive({
        usa_question_counties() |>
          filter(full == input$state_name)
      })
      
      cities_coords_filtered <- reactive({
        cities_coords |>
          filter(state == input$state_name)
        
      })
      gg4 = ggplot(usa_question_counties_choose_states()) +
        geom_sf_interactive(color = "darkgray",
                            linewidth = 0.1,
                            aes(fill = round(.data[[input$questions]]),
                                tooltip = paste0(str_replace_all(county, "'", " "),": ", round(.data[[input$questions]]), "%"),
                                data_id = paste0(str_replace_all(county, "'", " "), ", ", abbr))) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        geom_point(data = cities_coords_filtered(),
                   aes(x = x, y = y),
                   size = 1,
                   color = "black") +
        geom_text(data = cities_coords_filtered(),
                  aes(x = x, y = y + 60000, label = city),
                  size = 3,
                  color = "black") +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2.5, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg4 <- girafe(ggobj = gg4)
      gg4 <- girafe_options(x = gg4,
                            opts_hover(css = "stroke:black;stroke-width:0.2em;"))
      gg4
    }
  })
  
  # -----------------------------------------------
  # TAB 4: Metro-level map
  # -----------------------------------------------
  
  usa_question_metro <- reactive({
    
    question_metro <- climate |>
      select(GeoType, GeoID, GeoName, input$questions)
    
    # drop sf geometry
    
    cbsas_df <- cbsas |>
      st_drop_geometry()
    
    # left-join operation
    usa_question_metro <- cbsas |>
      filter(state_abbr != "AK", state_abbr != "HI") |>
      left_join(question_metro, by = c("GEOID" = "GeoID"))
    
    # filter by state using abbreviation
    usa_question_metro <- usa_question_metro  |>
      filter(state_name == input$state_name_metro)
    
    usa_question_metro
  })
  
  cities_coords_filtered_metro <- reactive({
    cities_coords |>
      filter(state == input$state_name_metro)
    
  })
  
  output$metroMap <- renderGirafe({
    
    usa_question1_metro <- reactive({
      
      question_metro <- climate |>
        select(GeoType, GeoID, GeoName, input$questions)
      
      cbsas |>
        filter(state_abbr != "AK", state_abbr != "HI") |>   # REMOVE ALASKA & HAWAII
        left_join(question_metro, by = c("GEOID" = "GeoID")) |>
        filter(
          input$state_name_metro == "All States" |
            state_name == input$state_name_metro
        ) 
    })
    
    cities_no_akh <- reactive({
      cities_coords |> filter(!(state %in% c("Alaska", "Hawaii")))
    })
    
    cbsas <- cbsas |> 
      filter(!(state_abbr %in% c("AK", "HI", "PR"))) 
    
    if(input$state_name_metro == "All States"){
      gg1_metro <- ggplot(
        usa_question1_metro() |> 
          filter(!(state_abbr %in% c("AK","HI")))
      ) +
        geom_sf_interactive(color = "darkgray",
                            linewidth = 0.1,
                            aes(
                              fill = round(.data[[input$questions]]),
                              tooltip = paste0(NAME_new,": ", round(.data[[input$questions]]), "%"),
                              data_id = paste0(NAME_new, ", ",state_name))) +
        geom_sf(
          data = us_state_map |> filter(!(abbr %in% c("AK","HI"))),
          color = "black",
          fill = NA
        ) +
        geom_point(
          data = cities_no_akh(),
          aes(x = x, y = y),
          size = 1,
          color = "black"
        ) +
        geom_text(
          data = cities_no_akh(),
          aes(x = x, y = y + 60000, label = city),
          size = 2,
          color = "black"
        )  +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2.5, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg10 <- girafe(ggobj = gg1_metro)
      gg10 <- girafe_options(x = gg10,
                            opts_hover(css = "stroke:black;stroke-width:0.2em;"))
      gg10
  
    }else{
      
      gg1_metro = ggplot(usa_question_metro()) +
        geom_sf(data = us_map("states") |> filter(full == input$state_name_metro),
                color = "darkgray",
                alpha = 0) +
        geom_sf_interactive(color = "black",
                            linewidth = 0.1,
                            aes(
                              fill = round(.data[[input$questions]]),
                              tooltip = paste0(NAME_new,": ", round(.data[[input$questions]]), "%"),
                              data_id = paste0(NAME_new, ", ",state_name))) +
        
        # geom_sf(color = "black",
        #         linewidth = 0.1,
        #         aes(fill = round(.data[[input$questions]]))) +
        scale_fill_stepsn(
          breaks = seq(0, 100, by = 5),
          limits = c(0, 100),
          colors = color_scheme,
          labels = paste0(seq(0, 100, by = 5), "%"),
          name = " "
        ) +
        geom_point(data = cities_coords_filtered_metro(),
                   aes(x = x, y = y),
                   size = 1,
                   color = "black") +
        geom_text(data = cities_coords_filtered_metro(),
                  aes(x = x, y = y + 60000, label = city),
                  size = 3,
                  color = "black") +
        labs(
          title = str_wrap(paste(description(), "(nat'l avg.", round(national_average(), 1),"%),","2024"), width = 60),
          y = " "
        ) +
        theme_void() +
        theme(legend.key.height = unit(2.5, "lines"),
              legend.text = element_text(size = 6)) +
        coord_sf()
      
      gg5 <- girafe(ggobj = gg1_metro)
      gg5 <- girafe_options(x = gg5,
                            opts_hover(css = "stroke:black;stroke-width:0.2em;"))
      gg5 
    }
  })
    
  
  # -----------------------------------------------
  # Barplots
  # -----------------------------------------------
  
  # first create yes and no columns, w/ agree & oppose variable
  
  climate_new <- reactive({
    
    climate2 <- climate |> 
      mutate(
        yes = climate[[input$questions]],
        no  = climate[[paste0(input$questions, "Oppose")]]
      )
    
    climate3 <- climate2|>
      select(GeoName, GeoType, yes, no) |>
      pivot_longer(cols = c(yes, no),
                   names_to = "Response",
                   values_to = "Percent") |>
      filter(GeoType %in% c("state","national")) |>
      select(-GeoType)
    
    unsure <- climate3 |>
      group_by(GeoName) |>
      summarize(Percent = 100 - sum(Percent)) |>
      mutate(Response = "unsure") |>
      select(GeoName, Response, Percent)
    
    final <- rbind(unsure, climate3)
    
    final |>
      arrange(GeoName)
    
  })
  
  # output$barplotPercent <- renderGirafe({
  #   
  #   plot <- climate_new() |>
  #     filter(GeoName == "US")
  #     
  #     p <- ggplot(plot, aes(x = GeoName,
  #                        y = Percent,
  #                        fill = Response,
  #                        tooltip = paste0(Response, ": ", Percent, "%")
  #                        )) +
  #       geom_col_interactive(position = "fill") +
  #       coord_flip() +
  #       scale_fill_manual(values = c(
  #         "yes" = "#FCC36C", 
  #         "no" = "#98B2D3",
  #         "unsure" = "#f2f2f2")) +
  #       labs(
  #         title = "Public Opinion Estimates, US, 2024",
  #         x = " ",
  #         y = " "
  #       ) +
  #       theme_minimal()
  #   
  #   
  #     girafe(ggobj = p)
  # })
  
  output$barplotPercent <- renderPlotly({
    
    plot <- climate_new() |>
      filter(GeoName == "US")
    
    p <- ggplot(plot, aes(x = GeoName,
                          y = Percent,
                          fill = Response
    )) +
      geom_col(position = "fill") +
      coord_flip() +
      scale_fill_manual(values = c(
        "yes" = "#3ba14c", 
        "no" = "#9556c4",
        "unsure" = "#f2f2f2"
      )) +
      labs(
        title = "Public Opinion Estimates, US, 2024",
        x = " ",
        y = " "
      ) +
      theme_minimal()
    
    
    ggplotly(p)
  })
  
  output$stateBarplot <- renderGirafe({
    
    plot_data <- climate_new() |> 
      filter(GeoName != "US")
    
    p <- ggplot(plot_data, aes(
      x = GeoName,
      y = Percent,
      fill = Response,
      tooltip = paste0(Response, ": ", Percent, "%"),
      data_id = GeoName
    )) +
      geom_col_interactive(position = "fill") +
      coord_flip() +
      scale_fill_manual(values = c(
        "yes" = "#3ba14c", 
        "no" = "#9556c4",
        "unsure" = "#f2f2f2"
      )) +
      labs(
        title = "Public Opinion Estimates by State, 2024",
        x = " ",
        y = " "
      ) +
      theme_minimal()
    
    girafe(ggobj = p)
  })
  
  
}

# =======================================================
# Run the application
# =======================================================
shinyApp(ui = ui, server = server)