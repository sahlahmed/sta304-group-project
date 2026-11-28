library(shiny)
library(dplyr)
library(bslib)
library(readxl)
library(colourpicker)

lecture <- read_excel("lecture.xlsx")

ui <- page_navbar(
  title = "Fatigue & Focus Within Each Hour in Lectures",
  selected = "About",
  fillable = TRUE,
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
      
      fillable = TRUE,
      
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
        if (input$measure == "fatigue") "Fatigue" else "Note-Taking Intensity",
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
        if (input$measure == "fatigue") "Fatigue" else "Note-Taking Intensity",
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
    if (input$plot_type == "distribution") {
      "This graph shows how student responses are distributed across the selected lecture hour."
    } else {
      "This graph compares student responses from Thursday and Friday for the selected lecture hour."
    }
  })
  
  output$summary <- renderTable({
    x <- lecture[[col()]]
    
    validate(
      need(
        is.numeric(x),
        "The selected response column could not be found or is not numeric."
      )
    )
    
    section_codes <- c("0", "1")
    section_names <- c("Thursday", "Friday")
    
    summary_rows <- lapply(seq_along(section_codes), function(i) {
      in_section <- !is.na(lecture$section) &
        as.character(lecture$section) == section_codes[i]
      
      section_scores <- x[in_section]
      section_scores <- section_scores[is.finite(section_scores)]
      
      data.frame(
        Section = section_names[i],
        Responses = length(section_scores),
        Mean = if (length(section_scores) > 0) {
          mean(section_scores)
        } else {
          NA_real_
        },
        SD = if (length(section_scores) > 1) {
          sd(section_scores)
        } else {
          NA_real_
        }
      )
    })
    
    do.call(rbind, summary_rows)
  }, digits = 2)
}

shinyApp(ui, server)