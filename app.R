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

  nav_panel(
    "Lecture Analysis",
    layout_sidebar(
      sidebar = sidebar(
        title = "Settings",

        selectInput(
          "plot_type",
          "What would you like to see?",
          choices = c(
            "Distribution of One Variable" = "distribution",
            "Comparison Across Lecture Sections" = "boxplot"
          )
        ),

        conditionalPanel(
          condition = "input.plot_type == 'distribution'",
          selectInput(
            "section",
            "Which Lecture?",
            choices = c(
              "Both",
              "Thursday" = "0",
              "Friday" = "1"
            )
          )
        ),

        selectInput("hour", "Which Hour?", choices = 1:3),

        selectInput(
          "measure",
          "What Are You Analyzing?",
          choices = c(
            "Note-Taking Intensity (1-10)" = "notes",
            "Fatigue Level (1-10)" = "fatigue"
          )
        ),

        conditionalPanel(
          condition = "input.plot_type == 'distribution'",
          sliderInput("bins", "Bins", min = 5, max = 15, value = 10)
        ),

        colourInput("bar_colour", "Change Graph Colour?", value = "darkblue"),
        checkboxInput("show_summary", "Show Summary", value = TRUE)
      ),

      conditionalPanel(
        condition = "input.plot_type == 'distribution'",
        card(
          card_header("Distribution of Responses"),
          plotOutput("hist", height = "400px")
        )
      ),

      conditionalPanel(
        condition = "input.plot_type == 'boxplot'",
        card(
          card_header("Comparison Across Lecture Sections"),
          plotOutput("boxplot", height = "400px")
        )
      ),

      conditionalPanel(
        condition = "input.show_summary",
        card(
          card_header("Summary Statistics by Section"),
          tableOutput("summary")
        )
      ),
      
      card(
        textOutput("description")
      )
    )
  )
)

server <- function(input, output, session) {
  col <- reactive(paste0(input$measure, input$hour))

  measure_label <- reactive({
    if (input$measure == "fatigue") {
      "Fatigue Score (1-10)"
    } else {
      "Note-Taking Intensity (1-10)"
    }
  })

  chosen <- reactive({
    if (input$section == "Both") {
      lecture
    } else {
      lecture[lecture$section == as.numeric(input$section), ]
    }
  })

  output$hist <- renderPlot({
    hist(
      chosen()[[col()]],
      breaks = input$bins,
      col = input$bar_colour,
      border = "white",
      main = paste(
        "Distribution of",
        if (input$measure == "fatigue") "Fatigue" else "Note-Taking Intensity",
        "- Hour",
        input$hour
      ),
      xlab = paste0(measure_label(), " (Hour ", input$hour, ")"),
      ylab = "Number of Students",
      xaxt = "n"
    )

    axis(1, at = 1:10, labels = 1:10)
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
      main = paste(
        if (input$measure == "fatigue") "Fatigue" else "Note-Taking Intensity",
        "- Hour",
        input$hour,
        "by Lecture Section"
      ),
      xlab = "Lecture Section",
      ylab = measure_label()
    )
    
    output$description <- renderText({
      "This graph illustrates the distribution of student responses across the selected lecture hour."
    })
  })

  output$summary <- renderTable({
    x <- lecture[[col()]]

    data.frame(
      Section = c("Thursday", "Friday"),
      Responses = tapply(!is.na(x), lecture$section, sum),
      Mean = tapply(x, lecture$section, mean, na.rm = TRUE),
      SD = tapply(x, lecture$section, sd, na.rm = TRUE)
    )
  })
}

shinyApp(ui, server)
