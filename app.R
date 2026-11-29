#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
#Install Themepark
#remotes::install_github("MatthewBJane/ThemePark")
library(ThemePark)


# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel(
    title = div(
      "Sleep Data",
      style = "color: #a62675ff; padding: 15px; border-radius: 5px; font-weight: bold; font-family: 'Chalkboard SE';"
    ),
    windowTitle = "Sleep Data"
  ),
  
  # Sidebar with a slider input for number of bins 
  fluidRow(
    column(
      width = 3,
      wellPanel(
        style = "font-family: 'Chalkboard SE', sans-serif; font-size: 14px; color: #a62675ff;",
        width = 3,
        checkboxGroupInput("gender",
                           "Select Gender to View",
                           choices = c("Male", "Female")),
        checkboxGroupInput("occupation",
                           "Select occupation to View",
                           choices = c("Software Engineer",
                                       "Doctor",
                                       "Sales Representative",
                                       "Teacher",
                                       "Nurse",
                                       "Engineer",            
                                       "Accountant",
                                       "Scientist",
                                       "Lawyer",
                                       "Salesperson",
                                       "Manager"))
        
      ),
      div(
        style = "padding: 10px; overflow: visible;",
        plotlyOutput("ocdistPlot", height = "420px")
      )
    ),
    
    
    
    # Show a plot of the generated distribution
    column(
      width = 9,
      wellPanel(
        fluidRow(
          column(plotlyOutput("agePlot"),
                 width = 6),
          column(plotlyOutput("qualPlot"),
                 width = 6)
        )),
      wellPanel(
        fluidRow(
          column(plotlyOutput("physPlot"),
                 width = 6),
          column(plotlyOutput("stressPlot"),
                 width = 6)
        )
      )
    )
  )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  sleep <- read.csv("/Users/kaylafoht/Desktop/School/2026_Fall/DATA_824/Final/Sleep_health_and_lifestyle_dataset.csv")
  sleep$BMI.Category[sleep$BMI.Category == "Normal Weight"] <- "Normal"
  filtered_sleep <- reactive({
    req(input$occupation) 
    req(input$gender)
    
    sleep %>%
      filter(Occupation %in% input$occupation) %>%
      filter(Gender %in% input$gender)
  })
  
  
  output$agePlot <- renderPlotly({
    
    # draw the histogram with the specified number of bins
    p <- ggplot(data = filtered_sleep(), 
                aes(x = Sleep.Duration, 
                    y = Age, 
                    fill = BMI.Category,
                    text = paste0(
                      "<b>Sleep Duration:</b> ", Sleep.Duration, "<br>",
                      "<b>Age:</b> ", Age, "<br>",
                      "<b>BMI Category:</b> ", BMI.Category, "<br>",
                      "<b>Occupation:</b> ", Occupation
                    ))) +
      geom_point(size = 3) +
      labs(title = "Hours of Sleep vs Age", x = "Hours of Sleep", y = "Age", fill = "BMI Category") +
      theme_barbie() +
      theme(
        text = element_text(family = "Chalkboard SE, Comic Sans MS, cursive"),
        panel.grid.major = element_line(color = "white"),
        plot.title = element_text(size = 14, face = "bold"),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 10),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 10),
        plot.background = element_blank()
      )
    

    ggplotly(p, tooltip = "text") %>%
      layout(
        font = list(family = "Chalkboard SE, Comic Sans MS, sans-serif"),
        paper_bgcolor = "rgba(0,0,0,0)", # Makes outer box transparent inside wellPanel
        plot_bgcolor = "#FDE8F2",        # Keeps inside of the plot pink
        legend = list(bgcolor = "rgba(0,0,0,0)") # Makes legend background transparent
      )
  })
  
  output$qualPlot <- renderPlotly({
    
    

    p <- ggplot(data = filtered_sleep(), aes(x = Sleep.Duration, 
                                             y = Quality.of.Sleep, 
                                             fill = BMI.Category,
                                             text = paste0(
                                               "<b>Sleep Duration:</b> ", Sleep.Duration, "<br>",
                                               "<b>Quality of Sleep:</b> ", Quality.of.Sleep, "<br>",
                                               "<b>BMI Category:</b> ", BMI.Category, "<br>",
                                               "<b>Occupation:</b> ", Occupation
                                             ))) +
      geom_point(size = 3) +
      labs(title = "Hours of Sleep vs Quality of Sleep", x = "Hours of Sleep", y = "Quality of Sleep", fill = "BMI Category") +
      theme_barbie() +
      theme(
        text = element_text(family = "Chalkboard SE, Comic Sans MS, cursive"),
        panel.grid.major = element_line(color = "white"),
        plot.title = element_text(size = 14, face = "bold"),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 10),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 10),
        plot.background = element_blank()
      )
    

    ggplotly(p, tooltip = "text") %>%
      layout(
        font = list(family = "Chalkboard SE, Comic Sans MS, sans-serif"),
        paper_bgcolor = "rgba(0,0,0,0)", # Makes outer box transparent inside wellPanel
        plot_bgcolor = "#FDE8F2",        # Keeps inside of the plot pink
        legend = list(bgcolor = "rgba(0,0,0,0)") # Makes legend background transparent
      )
  })
  
  output$physPlot <- renderPlotly({
    
    
    # draw the histogram with the specified number of bins
    p <- ggplot(data = filtered_sleep(), aes(x = Sleep.Duration, 
                                             y = Physical.Activity.Level, 
                                             fill = BMI.Category,
                                             text = paste0(
                                               "<b>Sleep Duration:</b> ", Sleep.Duration, "<br>",
                                               "<b>Physical Activity Level:</b> ", Physical.Activity.Level, "<br>",
                                               "<b>BMI Category:</b> ", BMI.Category, "<br>",
                                               "<b>Occupation:</b> ", Occupation
                                             ))) +
      geom_point(size = 3) +
      labs(title = "Hours of Sleep vs Physical Activity Level", x = "Hours of Sleep", y = "Physical Activity Level", fill = "BMI Category") +
      theme_barbie() +
      theme(
        text = element_text(family = "Chalkboard SE, Comic Sans MS, cursive"),
        panel.grid.major = element_line(color = "white"),
        plot.title = element_text(size = 14, face = "bold"),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 10),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 10),
        plot.background = element_blank()
      )
    
    # 2. Convert it to an interactive plot
    ggplotly(p, tooltip = "text") %>%
      layout(
        font = list(family = "Chalkboard SE, Comic Sans MS, sans-serif"),
        paper_bgcolor = "rgba(0,0,0,0)", # Makes outer box transparent inside wellPanel
        plot_bgcolor = "#FDE8F2",        # Keeps inside of the plot pink
        legend = list(bgcolor = "rgba(0,0,0,0)") # Makes legend background transparent
      )
  })
  
  output$stressPlot <- renderPlotly({
    
    
    # draw the histogram with the specified number of bins
    p <- ggplot(data = filtered_sleep(), aes(x = Sleep.Duration, 
                                             y = Stress.Level, 
                                             fill = BMI.Category,
                                             text = paste0(
                                               "<b>Sleep Duration:</b> ", Sleep.Duration, "<br>",
                                               "<b>Stress Level:</b> ", Stress.Level, "<br>",
                                               "<b>BMI Category:</b> ", BMI.Category, "<br>",
                                               "<b>Occupation:</b> ", Occupation
                                             ))) +
      geom_point(size = 3) +
      labs(title = "Hours of Sleep vs Stress Level", x = "Hours of Sleep", y = "Stress Level", fill = "BMI Category") +
      theme_barbie() +
      theme(
        text = element_text(family = "Chalkboard SE, Comic Sans MS, cursive"),
        panel.grid.major = element_line(color = "white"),
        plot.title = element_text(size = 14, face = "bold"),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 10),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 10),
        plot.background = element_blank()
      )
    
    # 2. Convert it to an interactive plot
    ggplotly(p, tooltip = "text") %>%
      layout(
        font = list(family = "Chalkboard SE, Comic Sans MS, sans-serif"),
        paper_bgcolor = "rgba(0,0,0,0)", # Makes outer box transparent inside wellPanel
        plot_bgcolor = "#FDE8F2",        # Keeps inside of the plot pink
        legend = list(bgcolor = "rgba(0,0,0,0)") # Makes legend background transparent
      )
  })
  
  output$ocdistPlot <- renderPlotly({
    
    oc_color <- c(
      "Software Engineer"    = "#FFFFFF", # Pure White
      "Doctor"               = "#FFF0F5", # Lavender Blush
      "Sales Representative" = "#FADADD", # Pale Pink
      "Teacher"              = "#F49AC2", # Pastel Magenta
      "Nurse"                = "#FF69B4", # Hot Pink
      "Engineer"             = "#FF1493", # Deep Pink
      "Accountant"           = "#E30B5C", # Raspberry
      "Scientist"            = "#C71585", # Medium Violet Red
      "Lawyer"               = "#9E1B52", # Dark Crimson Pink
      "Salesperson"          = "#67032F", # Deep Plum Rose
      "Manager"              = "#D8A1C4"  # Muted Lilac Pink
    )
    
    
    
    df <- filtered_sleep() %>% count(Occupation)
    plot_ly(
      df,
      labels = ~Occupation,
      values = ~n,
      type = "pie",
      hovertemplate = "<b>%{label}</b><br>Count: %{value}<br>Share: %{percent}<extra></extra>",
      marker = list(
        colors = oc_color[df$Occupation],
        line = list(color = "#000000", width = 1.5)
        )
    )%>%
      layout(
        margin = list(l = 10, r = 10, t = 20, b = 20),
        legend = list(
          orientation = "h",
          x = 0.5,
          xanchor = "center",
          y = -0.15,
          yanchor = "top",
          automargin = FALSE, # Stops Plotly from pushing the legend onto the pie
          font = list(size = 10)
        )
      )
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
