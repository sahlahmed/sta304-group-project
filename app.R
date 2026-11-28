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
    "The most common fatigue score was 3."
  ),
  "distribution_fatigue_2_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.37.",
    "The most common fatigue score was 7."
  ),
  "distribution_fatigue_3_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.04.",
    "The most common fatigue score was 8."
  ),
  
  "distribution_fatigue_1_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the first hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 4.30.",
    "The most common fatigue score was 3."
  ),
  "distribution_fatigue_2_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.45.",
    "The most common fatigue score was 5."
  ),
  "distribution_fatigue_3_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.05.",
    "The most common fatigue scores were 8 and 10."
  ),
  
  "distribution_fatigue_1_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the first hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 3.45.",
    "The most common fatigue scores were 1, 2, and 3."
  ),
  "distribution_fatigue_2_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the second hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 5.31.",
    "The most common fatigue score was 7."
  ),
  "distribution_fatigue_3_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the third hour of lecture, students had an average fatigue score",
    "(ranked from 1-10) of 7.03.",
    "The most common fatigue score was 8."
  ),
  
  # Distribution: Notes
  "distribution_notes_1_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.41.",
    "The most common note-taking intensity score was 10."
  ),
  "distribution_notes_2_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.47.",
    "The most common note-taking intensity score was 7."
  ),
  "distribution_notes_3_Both" = paste(
    "49 student responses across both lecture sections.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 4.14.",
    "The most common note-taking intensity score was 1."
  ),
  
  "distribution_notes_1_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.20.",
    "The most common note-taking intensity scores were 1 and 10."
  ),
  "distribution_notes_2_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.80.",
    "The most common note-taking intensity scores were 1 and 7."
  ),
  "distribution_notes_3_Thursday" = paste(
    "20 student responses from the Thursday lecture section.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.00.",
    "The most common note-taking intensity score was 1."
  ),
  
  "distribution_notes_1_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the first hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 6.55.",
    "The most common note-taking intensity scores were 4 and 10."
  ),
  "distribution_notes_2_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the second hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 5.24.",
    "The most common note-taking intensity score was 7."
  ),
  "distribution_notes_3_Friday" = paste(
    "29 student responses from the Friday lecture section.",
    "In the third hour of lecture, students had an average note-taking intensity score",
    "(ranked from 1-10) of 3.55.",
    "The most common note-taking intensity score was 3."
  ),
  
  # Boxplot comparisons
  "boxplot_fatigue_1" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the first hour of lecture, the Thursday section had a median fatigue score of 3, ",
    "meanwhile the Friday section had a median of 3."
  ),
  "boxplot_fatigue_2" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the second hour of lecture, the Thursday section had a median fatigue score of 5, ",
    "meanwhile the Friday section had a median of 6."
  ),
  "boxplot_fatigue_3" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the third hour of lecture, the Thursday section had a median fatigue score of 8, ",
    "meanwhile the Friday section had a median of 8."
  ),
  
  "boxplot_notes_1" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the first hour of lecture, the Thursday section had a median note-taking intensity score of 8, ",
    "meanwhile the Friday section had a median of 7."
  ),
  "boxplot_notes_2" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the second hour of lecture, the Thursday section had a median note-taking intensity score of 7, ",
    "meanwhile the Friday section had a median of 5."
  ),
  "boxplot_notes_3" = paste(
    "20 students in the Thursday section and 29 students in the Friday section.",
    "In the third hour of lecture, the Thursday section had a median note-taking intensity score of 5.5, ",
    "meanwhile the Friday section had a median of 3."
  )
)

ui <- page_navbar(
  title = "Fatigue & Focus Within Each Hour in Lectures",
  selected = "About",
  fillable = FALSE,
  navbar_options = navbar_options(
    bg = "#294C60",
    theme = "dark",
    underline = FALSE
  ),
  theme = bs_theme(
    bootswatch = "minty",
    primary = "grey",
    base_font = font_google("Lato"),
    heading_font = font_google("Calibri")
  ),
  
  nav_panel(
    "About",
    card(
      card_header("About this app"),
      
      h4("Have you ever felt your focus start to fade during a lecture, even while you're trying to keep up with your notes?"),
      
      p(
        "We surveyed UofT STA304 students about their note-taking ",
        "and fatigue during the first three hours of lecture. Use this app ",
        "to explore their responses by hour and lecture section."
      ),
      
      tags$a(
        href = "https://www.theodysseyonline.com/17-relatable-college-memes",
        target = "_blank",
        tags$img(
          src = "https://www.theodysseyonline.com/media-library/image.jpg?id=15127221&quality=80&width=800",
          alt = "The four stages of a 9am lecture",
          style = "max-width: 500px; width: 100%; height: auto; border-radius: 8px;"
        )
      ),
      
      p("Hour 1: taking detailed notes. Hour 3: barely alive."),
      
      h4("How do I use it?"),
      tags$ul(
        tags$li("Choose whether to view a response distribution or compare lecture sections."),
        tags$li("Choose the lecture hour and whether to look at notes or fatigue."),
        tags$li("For a distribution, choose Thursday, Friday, or both sections."),
        tags$li("For a distribution, you can also change the number of bins and graph colour.")
      ),
      
      h4("What do the graphs show?"),
      tags$ul(
        tags$li("A distribution shows how students' responses are spread across scores."),
        tags$li("A comparison shows how Thursday and Friday responses differ.")
      ),
      
      h4("What are the summary statistics?"),
      p(
        "Responses is the number of students with a recorded score. ",
        "Mean is the average score, and SD describes how much the scores vary."
      )
    )
  ),
  
  nav_panel(
    "Lecture Analysis",
    layout_sidebar(
      sidebar = sidebar(
        title = "Settings",
        width = 340,
        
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
          sliderInput("bins", "Bins", min = 5, max = 10, value = 10),
          sliderInput(
            "hist_y_max",
            "Y-axis maximum",
            min = 5,
            max = 50,
            value = 10,
            step = 1
          )
        ),
        
        colourInput("bar_colour", "Change Graph Colour?", value = "darkblue"),
        checkboxInput("show_summary", "Show Summary", value = TRUE)
      ),
      
      fillable = FALSE,
      
      conditionalPanel(
        condition = "input.plot_type == 'distribution'",
        card(
          card_header("Distribution of Responses"),
          plotOutput("hist", height = "550px")
        )
      ),
      
      conditionalPanel(
        condition = "input.plot_type == 'boxplot'",
        card(
          card_header("Comparison Across Lecture Sections"),
          plotOutput("boxplot", height = "550px")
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
      lecture[
        !is.na(lecture$section) &
          as.character(lecture$section) == input$section,
        ,
        drop = FALSE
      ]
    }
  })
  
  output$hist <- renderPlot({
    x <- chosen()[[col()]]
    
    validate(
      need(
        is.numeric(x),
        "The selected response column could not be found or is not numeric."
      )
    )
    
    x <- x[is.finite(x) & x >= 1 & x <= 10]
    
    validate(
      need(
        length(x) > 0,
        "There are no recorded responses for this selection."
      )
    )
    
    breaks <- seq(0.5, 10.5, length.out = input$bins + 1)
    
    histogram <- hist(
      x,
      breaks = breaks,
      plot = FALSE,
      include.lowest = TRUE
    )
    
    score_bins <- cut(
      1:10,
      breaks = breaks,
      include.lowest = TRUE,
      labels = FALSE
    )
    
    bin_labels <- vapply(seq_len(input$bins), function(i) {
      scores <- (1:10)[score_bins == i]
      
      if (length(scores) == 1) {
        as.character(scores)
      } else {
        paste0(min(scores), "–", max(scores))
      }
    }, character(1))
    
    plot(
      histogram,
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
      xlim = c(0.5, 10.5),
      ylim = c(0, input$hist_y_max),
      xaxt = "n",
      yaxt = "n"
    )
    
    axis(1, at = histogram$mids, labels = bin_labels)
    axis(2, at = seq(0, 50, by = 10), las = 1)
  })
  
  output$boxplot <- renderPlot({
    x <- lecture[[col()]]
    
    validate(
      need(
        is.numeric(x),
        "The selected response column could not be found or is not numeric."
      )
    )
    
    section_label <- factor(
      as.character(lecture$section),
      levels = c("0", "1"),
      labels = c("Thursday", "Friday")
    )
    
    keep <- is.finite(x) & !is.na(section_label)
    
    box_data <- data.frame(
      score = x[keep],
      section = droplevels(section_label[keep])
    )
    
    validate(
      need(
        length(unique(box_data$section)) == 2,
        "Both Thursday and Friday need recorded responses for this comparison."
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
      ylab = measure_label(),
      ylim = c(0.5, 10.5),
      yaxt = "n"
    )
    
    axis(2, at = 1:10, labels = 1:10, las = 1)
  })
  
  output$description <- renderText({
    plot_description()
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
  }, digits = 2)
}

shinyApp(ui, server)