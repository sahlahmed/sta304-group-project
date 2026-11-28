library(shiny)
library(dplyr)
library(bslib)
library(readxl)
library(colourpicker)

lecture <- read_excel("lecture.xlsx")

descriptions <- list(
  
  # Distribution: Fatigue
  "distribution_fatigue_1_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the first hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 3.80.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_2_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.37.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_3_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.04.",
    "The most common fatigue score was TODO."
  ),
  
  "distribution_fatigue_1_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the first hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 4.30.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_2_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.45.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_3_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.05.",
    "The most common fatigue score was TODO."
  ),
  
  "distribution_fatigue_1_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the first hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 3.45.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_2_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.31.",
    "The most common fatigue score was TODO."
  ),
  "distribution_fatigue_3_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.03.",
    "The most common fatigue score was TODO."
  ),
  
  # Distribution: Notes
  "distribution_notes_1_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.41.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_2_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.47.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_3_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 4.14.",
    "The most common fatigue score was TODO."
  ),
  
  "distribution_notes_1_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.20.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_2_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.80.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_3_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.00.",
    "The most common fatigue score was TODO."
  ),
  
  "distribution_notes_1_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.55.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_2_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.24.",
    "The most common fatigue score was TODO."
  ),
  "distribution_notes_3_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 3.55.",
    "The most common fatigue score was TODO."
  ),
  
  # Boxplot comparisons
  "boxplot_fatigue_1" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the first hour of lecture, "
  ),
  "boxplot_fatigue_2" = "Your description here.",
  "boxplot_fatigue_3" = "Your description here.",
  
  "boxplot_notes_1" = "Your description here.",
  "boxplot_notes_2" = "Your description here.",
  "boxplot_notes_3" = "Your description here."
)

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
  plot_description <- reactive({
    
    if (input$plot_type == "distribution") {
      
      section_name <- switch(
        input$section,
        "0" = "Thursday",
        "1" = "Friday",
        "Both" = "Both"
      )
      
      key <- paste(
        "distribution",
        input$measure,
        input$hour,
        section_name,
        sep = "_"
      )
      
    } else {
      
      key <- paste(
        "boxplot",
        input$measure,
        input$hour,
        sep = "_"
      )
      
    }
    
    description <- descriptions[[key]]
    
    if (is.null(description)) {
      return("No description available for this selection.")
    }
    
    description
  })
  
  col <- reactive(paste0(input$measure, input$hour))

  measure_label <- reactive({
    if (input$measure == "fatigue") {
      "Fatigue Score (1-10)"
    } else {
      "Note-Taking Intensity (1-10)"
    }
  })

  chosen <- reactive({
    if (is.null(input$section) || input$section == "Both") {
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
        tools::toTitleCase(input$measure),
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
        measure_label(),
        "- Hour",
        input$hour,
        "by Lecture Section"
      ),
      xlab = "Lecture Section",
      ylab = measure_label()
    )
  })

  output$summary <- renderTable({
    x <- lecture[[col()]]
    
    data.frame(
      Section = c("Thursday", "Friday", "Both"),
      Responses = c(
        sum(!is.na(x[lecture$section == 0])),
        sum(!is.na(x[lecture$section == 1])),
        sum(!is.na(x))
      ),
      Mean = c(
        mean(x[lecture$section == 0], na.rm = TRUE),
        mean(x[lecture$section == 1], na.rm = TRUE),
        mean(x, na.rm = TRUE)
      ),
      Median = c(
        median(x[lecture$section == 0], na.rm = TRUE),
        median(x[lecture$section == 1], na.rm = TRUE),
        median(x, na.rm = TRUE)
      ),
      SD = c(
        sd(x[lecture$section == 0], na.rm = TRUE),
        sd(x[lecture$section == 1], na.rm = TRUE),
        sd(x, na.rm = TRUE)
      )
    )
    })
  output$description <- renderText({
    plot_description()
  })
}

shinyApp(ui, server)
