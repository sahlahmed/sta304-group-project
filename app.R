library(shiny)
library(dplyr)
library(bslib)
library(readxl)
library(colourpicker)

lecture <- read_excel("lecture.xlsx")

ui <- page_navbar(
  title = "Fatigue & Focus Within Each Hour in Lectures",
  fillable = FALSE,
  theme = bs_theme(
    bootswatch = "minty",
    primary = "grey",
    base_font = font_google("Lato"),
    heading_font = font_google("Calibri")
  ),
  
  nav_panel("Lecture Analysis",
            layout_sidebar(
              sidebar = sidebar(
                title = "Settings",
                
                selectInput(
                  "plot_type",
                  "What would you like to see?",
                  choices = c(
                    "Distribution of one variable" = "distribution",
                    "Comparison across lecture sections" = "boxplot"
                  )
                ),
                
                conditionalPanel(
                  condition = "input.plot_type == 'distribution'",
                  selectInput(
                    "section",
                    "What lecture?",
                    choices = c(
                      "Both",
                      "Thursday" = "0",
                      "Friday" = "1"
                    )
                  )
                ),
                
                selectInput("hour", "Which hour?", choices = 1:3),
                
                selectInput(
                  "measure",
                  "What are you analyzing?",
                  choices = c(
                    "Notes" = "notes",
                    "Fatigue" = "fatigue"
                  )
                ),
                
                conditionalPanel(
                  condition = "input.plot_type == 'distribution'",
                  sliderInput("bins", "Bins", min = 5, max = 15, value = 10)
                ),
                
                colourInput("bar_colour", "Change graph colour?", value = "darkblue"),
                
                checkboxInput("show_summary", "Show Summary", value = TRUE)
              ),
              
              conditionalPanel(
                condition = "input.plot_type == 'distribution'",
                card(
                  card_header("Distribution of responses"),
                  plotOutput("hist", height = "400px")
                )
              ),
              
              conditionalPanel(
                condition = "input.plot_type == 'boxplot'",
                card(
                  card_header("Comparison across lecture sections"),
                  plotOutput("boxplot", height = "400px")
                )
              ),
              
              conditionalPanel(
                condition = "input.show_summary",
                card(
                  card_header("Summary statistics by section"),
                  tableOutput("summary")
                )
              )
            )
  )
)

server <- function(input, output, session) {
  col <- reactive(paste0(input$measure, input$hour))
  
  chosen <- reactive({
    if (input$section == "Both") lecture
    else lecture[lecture$section == as.numeric(input$section), ]
  })
  
  output$hist <- renderPlot({
    hist(chosen()[[col()]],
         breaks = input$bins,
         col = input$bar_colour,
         border = "white",
         main = paste("Distribution of", input$measure, "- hour", input$hour),
         xlab = paste(input$measure, "(hour", input$hour, ")"),
         ylab = "Number of students")
  })
  
  output$boxplot <- renderPlot({
    x <- lecture[[col()]]
    
    section_label <- factor(
      lecture$section,
      levels = c(0, 1),
      labels = c("Thursday", "Friday")
    )
    
    keep <- !is.na(x) & !is.na(section_label)
    
    box_data <- data.frame(
      score = x[keep],
      section = droplevels(section_label[keep])
    )
    
    validate(
      need(
        length(unique(box_data$section)) == 2,
        "Both Thursday and Friday need responses for this comparison."
      )
    )
    
    boxplot(
      score ~ section,
      data = box_data,
      col = input$bar_colour,
      main = paste(input$measure, "- hour", input$hour, "by lecture section"),
      xlab = "Lecture section",
      ylab = paste(input$measure, "(hour", input$hour, ")")
    )
  })
  
  output$summary <- renderTable({
    x <- lecture[[col()]]
    data.frame(
      Section   = c(0, 1),
      Responses = tapply(!is.na(x), lecture$section, sum),
      Mean      = tapply(x, lecture$section, mean, na.rm = TRUE),
      SD        = tapply(x, lecture$section, sd, na.rm = TRUE)
    )
  })
}

shinyApp(ui, server)