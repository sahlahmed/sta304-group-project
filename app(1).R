library(shiny)
library(bslib)
library(readxl)
library(colourpicker)
library(DT)

# ------------------------------------------------------------------
# DATA
# ------------------------------------------------------------------
lecture <- read_excel("responses.xlsx")

# Readable labels and computed averages so codebook names never appear in plots/tables
lecture$section_label <- ifelse(lecture$section == 0, "Thursday", "Friday")
lecture$review_label  <- ifelse(lecture$review12h == 1, "Reviewed Same Day", "Did Not Review")
lecture$avg_fatigue   <- round((lecture$fatigue1 + lecture$fatigue2 + lecture$fatigue3) / 3, 2)
lecture$avg_notes     <- round((lecture$notes1 + lecture$notes2 + lecture$notes3) / 3, 2)

# Sample sizes computed from the data so the About tab never drifts
n_total <- nrow(lecture)
n_thu   <- sum(lecture$section == 0)
n_fri   <- sum(lecture$section == 1)
n_rev   <- sum(lecture$review12h == 1)

measure_label <- function(m) {
  if (m == "fatigue") "Cognitive Fatigue (1-10)" else "Note-Taking Intensity (1-10)"
}

var_choices <- c(
  "Lecture Section (Thu/Fri)" = "section",
  "Same-Day Review (Yes/No)" = "review12h",
  "Off-Task Time (Minutes)" = "offtask",
  "Average Cognitive Fatigue (1-10)" = "avg_fatigue",
  "Average Note-Taking Intensity (1-10)" = "avg_notes",
  "Cognitive Fatigue - Hour 1 (1-10)" = "fatigue1",
  "Cognitive Fatigue - Hour 2 (1-10)" = "fatigue2",
  "Cognitive Fatigue - Hour 3 (1-10)" = "fatigue3",
  "Note-Taking Intensity - Hour 1 (1-10)" = "notes1",
  "Note-Taking Intensity - Hour 2 (1-10)" = "notes2",
  "Note-Taking Intensity - Hour 3 (1-10)" = "notes3"
)

# Colour presets (first one is colour-blind safe: Okabe-Ito blue / orange)
palettes <- list(
  "Colour-blind safe (blue / orange)" = c("#0072B2", "#E69F00"),
  "Navy & gold"                       = c("#1F3A5F", "#E0A030"),
  "Teal & plum"                       = c("#1B7F79", "#8E3B7A"),
  "Greys (print friendly)"            = c("#4D4D4D", "#A6A6A6")
)

# ------------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------------
var_label <- function(v) names(var_choices)[match(v, var_choices)]
is_binary <- function(v) v %in% c("section", "review12h")

bin_factor <- function(v, x) {
  if (v == "section") {
    factor(ifelse(x == 0, "Thursday", "Friday"), levels = c("Thursday", "Friday"))
  } else {
    factor(ifelse(x == 0, "Did Not Review", "Reviewed Same Day"),
           levels = c("Did Not Review", "Reviewed Same Day"))
  }
}

safe_lim <- function(lo, hi, fallback) {
  if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi) || lo >= hi) fallback else c(lo, hi)
}

fmt_p <- function(p) if (is.na(p)) "NA" else if (p < 0.001) "< 0.001" else format(round(p, 3), nsmall = 3)
fmt_num <- function(x, digits = 1, suffix = "") {
  if (length(x) == 0 || is.na(x) || is.nan(x)) "-" else paste0(format(round(x, digits), nsmall = digits), suffix)
}

# Consistent, calmer base-graphics styling for every plot
base_par <- function() {
  par(mar = c(4.8, 4.8, 4.8, 1.2), las = 1, bty = "l",
      cex.main = 1.05, font.main = 2, col.main = "#1B2733",
      col.lab = "#33414E", col.axis = "#33414E", fg = "#5B6B7A")
}
soft_grid <- function() grid(col = "#DDE3EA", lty = 1)

# Wrap long plot titles onto two lines so they never get clipped
wt <- function(x, width = 58) paste(strwrap(x, width = width), collapse = "\n")

# One tidy, equal-width row of controls
control_row <- function(...) div(class = "control-grid", ...)

# Cards that size to their content (no clipping) and can be expanded full-screen
plot_card <- function(...) card(full_screen = TRUE, fill = FALSE, ...)

# Mixed ANOVA helpers (Section = between subjects, Hour = within subjects)
run_mixed_anova <- function(df, var) {
  cols <- paste0(var, 1:3)
  long_df <- data.frame(
    id      = factor(rep(seq_len(nrow(df)), 3)),
    Section = factor(rep(df$section_label, 3), levels = c("Thursday", "Friday")),
    Hour    = factor(rep(c("Hour 1", "Hour 2", "Hour 3"), each = nrow(df))),
    Score   = c(df[[cols[1]]], df[[cols[2]]], df[[cols[3]]])
  )
  list(data = long_df,
       fit = aov(Score ~ Section * Hour + Error(id / Hour), data = long_df))
}

anova_pvals <- function(fit) {
  s <- summary(fit)
  get_p <- function(stratum, term) {
    tab <- s[[stratum]][[1]]
    tab[["Pr(>F)"]][match(term, trimws(rownames(tab)))]
  }
  c(section = get_p("Error: id", "Section"),
    hour    = get_p("Error: id:Hour", "Hour"),
    inter   = get_p("Error: id:Hour", "Section:Hour"))
}

# RQ1 / RQ2 helpers
plot_hourly_trend <- function(df, prefix, label, ylim_val, col_thu, col_fri) {
  base_par()
  cols  <- paste0(prefix, 1:3)
  hours <- 1:3
  plot(hours, rep(NA, 3), xlim = c(0.8, 3.2), ylim = ylim_val, xaxt = "n",
       xlab = "Lecture Hour", ylab = paste("Mean", label),
       main = wt(paste("Mean", label, "Across Hours 1-3")))
  axis(1, at = 1:3, labels = c("Hour 1", "Hour 2", "Hour 3"))
  soft_grid()
  
  leg_lab <- c(); leg_col <- c(); leg_pch <- c()
  if (any(df$section == 0)) {
    m <- sapply(cols, function(c) mean(df[df$section == 0, ][[c]], na.rm = TRUE))
    lines(hours, m, type = "b", pch = 19, lwd = 3, cex = 1.3, col = col_thu)
    leg_lab <- c(leg_lab, "Thursday"); leg_col <- c(leg_col, col_thu); leg_pch <- c(leg_pch, 19)
  }
  if (any(df$section == 1)) {
    m <- sapply(cols, function(c) mean(df[df$section == 1, ][[c]], na.rm = TRUE))
    lines(hours, m, type = "b", pch = 17, lwd = 3, cex = 1.3, col = col_fri)
    leg_lab <- c(leg_lab, "Friday"); leg_col <- c(leg_col, col_fri); leg_pch <- c(leg_pch, 17)
  }
  legend("topleft", legend = leg_lab, col = leg_col, lwd = 3, pch = leg_pch, bty = "n")
}

interp_hourly_trend <- function(df, prefix, label) {
  m1 <- round(mean(df[[paste0(prefix, "1")]], na.rm = TRUE), 2)
  m3 <- round(mean(df[[paste0(prefix, "3")]], na.rm = TRUE), 2)
  direction <- if (m3 > m1) "increases" else if (m3 < m1) "decreases" else "stays flat"
  n_sec <- length(unique(df$section))
  tail_txt <- if (n_sec == 2) {
    " Compare the two lines to see whether Thursday and Friday follow the same trajectory."
  } else {
    paste0(" Only ", unique(df$section_label), " students are shown; choose \"Both Sections\" to compare days.")
  }
  paste0("Summary: Across the selected students (n = ", nrow(df), "), average ",
         tolower(label), " ", direction, " from ", m1, " in Hour 1 to ", m3, " in Hour 3.", tail_txt)
}

plot_hourly_hist <- function(df, prefix, label, hour_val, bins_val, xlim_val, section_input, col_thu, col_fri) {
  base_par()
  vals <- na.omit(df[[paste0(prefix, hour_val)]])
  fill_col <- if (section_input == "1") col_fri else col_thu
  hist(vals, breaks = bins_val, xlim = xlim_val, col = fill_col, border = "white",
       main = wt(paste(label, "- Hour", hour_val)),
       xlab = paste(label, "(Hour", hour_val, ")"), ylab = "Number of Students")
}

interp_hourly_hist <- function(df, prefix, hour_val) {
  vals <- na.omit(df[[paste0(prefix, hour_val)]])
  sd_val <- if (length(vals) > 1) round(sd(vals), 2) else NA
  paste0("Summary: In Hour ", hour_val, ", the average score is ", round(mean(vals), 2),
         " (median = ", median(vals), if (!is.na(sd_val)) paste0(", SD = ", sd_val) else "",
         "). Taller bars indicate the ratings most commonly reported by students.")
}

# Boxplot comparison of Thursday vs Friday for one hour (adapted from group mates' Lecture Analysis tab)
plot_hourly_box <- function(df, prefix, label, hour_val, ylim_val, col_thu, col_fri) {
  base_par()
  x   <- df[[paste0(prefix, hour_val)]]
  sec <- factor(df$section_label, levels = c("Thursday", "Friday"))
  keep <- !is.na(x) & !is.na(sec)
  box_data <- data.frame(score = x[keep], section = droplevels(sec[keep]))
  cols <- unname(c(Thursday = col_thu, Friday = col_fri)[levels(box_data$section)])
  boxplot(score ~ section, data = box_data, col = cols, ylim = ylim_val,
          main = wt(paste(label, "- Hour", hour_val, "by Lecture Section")),
          xlab = "Lecture Section", ylab = paste(label, "(Hour", hour_val, ")"))
  soft_grid()
}

interp_hourly_box <- function(df, prefix, label, hour_val) {
  x <- df[[paste0(prefix, hour_val)]]
  m <- tapply(x, factor(df$section_label, levels = c("Thursday", "Friday")), mean, na.rm = TRUE)
  if (sum(!is.na(m)) == 2) {
    paste0("Summary: In Hour ", hour_val, ", Thursday students average ", round(m[["Thursday"]], 2),
           " and Friday students average ", round(m[["Friday"]], 2), " on ", tolower(label),
           ". The box covers the middle half of responses, the thick line is the median, and any dots are unusually high or low answers.")
  } else {
    "Summary: Only one section is selected, so there is nothing to compare. Choose \"Both Sections\" to compare Thursday and Friday."
  }
}

table_hourly_summary <- function(df, prefix) {
  cols <- paste0(prefix, 1:3)
  rows <- lapply(sort(unique(df$section)), function(s) {
    sub <- df[df$section == s, ]
    data.frame(
      Section = ifelse(s == 0, "Thursday", "Friday"),
      Students = nrow(sub),
      `Hour 1 Mean` = round(mean(sub[[cols[1]]], na.rm = TRUE), 2),
      `Hour 2 Mean` = round(mean(sub[[cols[2]]], na.rm = TRUE), 2),
      `Hour 3 Mean` = round(mean(sub[[cols[3]]], na.rm = TRUE), 2),
      check.names = FALSE
    )
  })
  do.call(rbind, rows)
}

# ------------------------------------------------------------------
# THEME  (deep slate navbar, cool grey canvas, amber accent)
# ------------------------------------------------------------------
app_theme <- bs_theme(
  version = 5,
  bg = "#F3F6F8", fg = "#1B2733",
  primary = "#2F6F8F", secondary = "#5B6B7A",
  base_font = font_google("Source Sans 3", local = FALSE),
  heading_font = font_google("Bricolage Grotesque", local = FALSE),
  "border-radius" = "0.6rem"
) |>
  bs_add_rules("
    .navbar { background-color: #294C60 !important; }
    .navbar .navbar-brand { color: #FFFFFF !important; font-weight: 700; letter-spacing: 0.2px; }
    .navbar .nav-link { color: #C9D5DE !important; }
    .navbar .nav-link:hover { color: #FFFFFF !important; }
    .navbar .nav-link.active { color: #FFFFFF !important; box-shadow: inset 0 -3px 0 #E0A030; }
    .bslib-sidebar-layout > .sidebar { background-color: #E6EDF2; }
    .card { border: 1px solid #D3DCE3; box-shadow: none; }
    .card-header { background-color: #FFFFFF; font-weight: 600; border-bottom: 1px solid #E3E9EE; }
    .section-heading { border-left: 5px solid #E0A030; padding-left: 0.75rem; margin: 1.6rem 0 0.9rem 0; }
    .vb { background-color: #FFFFFF !important; color: #1B2733 !important; border: 1px solid #D3DCE3; border-left: 5px solid #2F6F8F; }
    .vb .value-box-title { color: #5B6B7A !important; }
    .vb .value-box-value { font-family: 'Bricolage Grotesque', sans-serif; font-weight: 700; }
    .interp { max-width: 75ch; }
    .hero-note { max-width: 75ch; color: #44525F; }
    .shiny-output-error-validation { color: #8A4B00; font-weight: 600; padding: 0.5rem 0; }
    .control-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(230px, 1fr)); gap: 0.25rem 1.25rem; align-items: start; background: #FFFFFF; border: 1px solid #D3DCE3; border-radius: 0.6rem; padding: 1rem 1.25rem 0.5rem; margin-bottom: 1rem; }
    .control-grid .shiny-input-container { width: 100% !important; max-width: none !important; margin-bottom: 0.5rem; }
    .card .control-grid { border: none; padding: 0; background: transparent; }
    :focus-visible { outline: 3px solid #E0A030 !important; outline-offset: 2px; }
  ")

# ------------------------------------------------------------------
# UI
# ------------------------------------------------------------------
ui <- page_navbar(
  title = "Fatigue & Focus Within Each Hour in Lectures",
  selected = "About",
  window_title = "STA304 Lecture Survey Explorer",
  fillable = FALSE,
  theme = app_theme,
  
  sidebar = sidebar(
    title = "Appearance",
    width = 300,
    selectInput("palette", "Colour preset", choices = c("Custom", names(palettes))),
    colourInput("col_thu", "Thursday / primary colour", value = "#0072B2"),
    colourInput("col_fri", "Friday / accent colour", value = "#E69F00"),
    hr(),
    checkboxInput("show_tables", "Show summary tables", value = TRUE)
  ),
  
  # ---------------- TAB 1: ABOUT (intro and how-to written by group mates) ----------------
  nav_panel(
    "About",
    card(
      fill = FALSE,
      card_header("About this app"),
      h4("Have you ever felt your focus start to fade during a lecture, even while you're trying to keep up with your notes?"),
      p("We surveyed UofT STA304 students about their note-taking and fatigue during the first three hours of lecture. Use this app to explore their responses by hour and lecture section."),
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
        tags$li(strong("Research Questions: "), "Work through our four research questions. Pick a lecture section at the top, then use the controls in each question to zoom in. For fatigue and note-taking you can view one hour as a histogram (how responses are spread) or as a boxplot (how Thursday and Friday differ), and change the number of bins."),
        tags$li(strong("Statistical Tests: "), "Run a test of your choice and see a written summary of what it found."),
        tags$li(strong("Colours: "), "Use the Appearance sidebar to change the plot colours or switch to a colour-blind safe preset."),
        tags$li(strong("Data: "), "Search, sort and download the raw responses.")
      ),
      h4("What do the graphs show?"),
      tags$ul(
        tags$li("A distribution shows how students' responses are spread across scores."),
        tags$li("A comparison shows how Thursday and Friday responses differ.")
      ),
      h4("What are the summary statistics?"),
      p("Students is the number of students in the group. Mean is the average score, and SD (standard deviation) describes how much the scores vary. You will see the SD in the written summaries under the charts.")
    ),
    card(
      card_header("Our research questions & caveats"),
      p("This interactive web app presents our STA304 survey results examining how student cognitive fatigue, note-taking intensity, off-task time, and same-day review habits behave across three-hour Thursday and Friday lecture sections."),
      tags$ul(
        tags$li(strong("RQ1 (Cognitive fatigue): "), "How does mean self-reported cognitive fatigue (1-10) change across Hours 1-3, and does this differ between Thursday and Friday?"),
        tags$li(strong("RQ2 (Note-taking intensity): "), "How does mean self-reported note-taking intensity (1-10) vary across Hours 1-3, and does this differ between sections?"),
        tags$li(strong("RQ3 (Off-task time): "), "Does mean time spent on non-lecture activities (in minutes, excluding breaks) differ between Thursday and Friday?"),
        tags$li(strong("RQ4 (Same-day review): "), "How likely are students to review course material on the same day of their lecture on Thursday versus Friday?")
      ),
      p(class = "interp", strong("Sample & caveats: "),
        paste0("The dataset contains ", n_total, " cleaned responses (", n_thu, " from Thursday LEC101 and ",
               n_fri, " from Friday LEC102). Because responses were collected via a convenience sample and rely on self-reported estimates, findings reflect this specific class rather than all university lectures, and small subgroup sizes (only ",
               n_rev, " of ", n_total, " students reviewed within 12 hours) limit statistical power."))
    )
  ),
  
  # ---------------- TAB 2: RESEARCH QUESTIONS ----------------
  nav_panel(
    "Research Questions",
    p(class = "hero-note mt-2",
      "Use the filters below to choose which students are included, and the sidebar to change plot colours. Every chart, table and summary updates to match."),
    control_row(
      selectInput("section", "Lecture section",
                  choices = c("Both Sections" = "Both", "Thursday" = "0", "Friday" = "1"))
    ),
    layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      value_box("Students in view", textOutput("vb_n"), class = "vb"),
      value_box("Average fatigue (1-10)", textOutput("vb_fatigue"), class = "vb"),
      value_box("Average note-taking (1-10)", textOutput("vb_notes"), class = "vb"),
      value_box("Reviewed same day", textOutput("vb_review"), class = "vb")
    ),
    selectInput(
      "rq_view", "Show which research question(s)?",
      choices = c(
        "All Research Questions (RQ1 - RQ4)" = "all",
        "RQ1: Cognitive Fatigue Across Hours 1-3" = "rq1",
        "RQ2: Note-Taking Intensity Across Hours 1-3" = "rq2",
        "RQ3: Non-Lecture (Off-Task) Time" = "rq3",
        "RQ4: Same-Day Review Likelihood" = "rq4"
      ),
      width = "420px"
    ),
    
    # RQ1
    conditionalPanel(
      condition = "input.rq_view == 'all' || input.rq_view == 'rq1'",
      h4("RQ1: Cognitive fatigue across lecture hours", class = "section-heading"),
      control_row(
        selectInput("rq1_chart", "Chart for selected hour",
                    choices = c("Histogram (distribution)" = "hist", "Boxplot (compare sections)" = "box")),
        selectInput("rq1_hour", "Hour shown in chart",
                    choices = c("Hour 1" = "1", "Hour 2" = "2", "Hour 3" = "3")),
        sliderInput("rq1_ylim", "Rating axis range (both charts)", min = 1, max = 10, value = c(1, 10), step = 1),
        conditionalPanel(
          condition = "input.rq1_chart == 'hist'",
          sliderInput("rq1_bins", "Histogram bins", min = 4, max = 12, value = 8)
        )
      ),
      layout_columns(
        col_widths = 12, fill = FALSE,
        plot_card(card_header("Mean cognitive fatigue across Hours 1-3"),
                  plotOutput("rq1_trend_plot", height = "420px"),
                  p(textOutput("rq1_trend_interp"), class = "text-muted mt-2 interp")),
        plot_card(card_header("Cognitive fatigue at the selected hour"),
                  plotOutput("rq1_hist_plot", height = "420px"),
                  p(textOutput("rq1_hist_interp"), class = "text-muted mt-2 interp"))
      ),
      conditionalPanel(
        condition = "input.show_tables",
        plot_card(card_header("RQ1 summary statistics: cognitive fatigue"), tableOutput("rq1_table"))
      )
    ),
    
    # RQ2
    conditionalPanel(
      condition = "input.rq_view == 'all' || input.rq_view == 'rq2'",
      h4("RQ2: Note-taking intensity across lecture hours", class = "section-heading"),
      control_row(
        selectInput("rq2_chart", "Chart for selected hour",
                    choices = c("Histogram (distribution)" = "hist", "Boxplot (compare sections)" = "box")),
        selectInput("rq2_hour", "Hour shown in chart",
                    choices = c("Hour 1" = "1", "Hour 2" = "2", "Hour 3" = "3")),
        sliderInput("rq2_ylim", "Rating axis range (both charts)", min = 1, max = 10, value = c(1, 10), step = 1),
        conditionalPanel(
          condition = "input.rq2_chart == 'hist'",
          sliderInput("rq2_bins", "Histogram bins", min = 4, max = 12, value = 8)
        )
      ),
      layout_columns(
        col_widths = 12, fill = FALSE,
        plot_card(card_header("Mean note-taking intensity across Hours 1-3"),
                  plotOutput("rq2_trend_plot", height = "420px"),
                  p(textOutput("rq2_trend_interp"), class = "text-muted mt-2 interp")),
        plot_card(card_header("Note-taking intensity at the selected hour"),
                  plotOutput("rq2_hist_plot", height = "420px"),
                  p(textOutput("rq2_hist_interp"), class = "text-muted mt-2 interp"))
      ),
      conditionalPanel(
        condition = "input.show_tables",
        plot_card(card_header("RQ2 summary statistics: note-taking intensity"), tableOutput("rq2_table"))
      )
    ),
    
    # RQ3
    conditionalPanel(
      condition = "input.rq_view == 'all' || input.rq_view == 'rq3'",
      h4("RQ3: Time spent on non-lecture (off-task) activities", class = "section-heading"),
      control_row(
        radioButtons("offtask_plot_type", "Chart type",
                     choices = c("Boxplot comparison" = "box", "Histogram" = "hist"), inline = TRUE),
        sliderInput("offtask_lim", "Minutes axis limit (zoom in/out)", min = 30, max = 200, value = 180, step = 10)
      ),
      plot_card(card_header("Non-lecture activities (minutes, excluding breaks)"),
                plotOutput("offtask_plot", height = "420px"),
                p(textOutput("offtask_interp"), class = "text-muted mt-2 interp")),
      conditionalPanel(
        condition = "input.show_tables",
        plot_card(card_header("RQ3 off-task time summary by section"), tableOutput("offtask_table"))
      )
    ),
    
    # RQ4
    conditionalPanel(
      condition = "input.rq_view == 'all' || input.rq_view == 'rq4'",
      h4("RQ4: Same-day review of course material", class = "section-heading"),
      sliderInput("review_ylim", "Percentage axis limit (%)", min = 20, max = 100, value = 100, step = 10),
      plot_card(card_header("Percentage of students reviewing material within the same day"),
                plotOutput("review_plot", height = "420px"),
                p(textOutput("review_interp"), class = "text-muted mt-2 interp")),
      conditionalPanel(
        condition = "input.show_tables",
        plot_card(card_header("RQ4 same-day review counts & percentages"), tableOutput("review_table"))
      )
    )
  ),
  
  # ---------------- TAB 3: STATISTICAL TESTS ----------------
  nav_panel(
    "Statistical Tests",
    card(
      fill = FALSE,
      card_header("Choose a test and variables"),
      control_row(
        selectInput("t_section", "Lecture section",
                    choices = c("Both Sections" = "Both", "Thursday" = "0", "Friday" = "1"))
      ),
      control_row(
        selectInput(
          "test_choice", "Statistical test",
          choices = c(
            "Two-Way Mixed ANOVA (Hours 1-3 by Section)" = "anova",
            "Welch Two-Sample t-Test (Numeric Y by Binary X)" = "ttest",
            "Linear Regression & Correlation (Numeric Y vs. Numeric X)" = "lm",
            "Binary Logistic Regression (Binary Y vs. Numeric X)" = "logit",
            "Fisher's Exact Test (Binary Y vs. Binary X)" = "fisher"
          )
        ),
        conditionalPanel(
          condition = "input.test_choice == 'anova'",
          selectInput("anova_var", "Repeated measure (Y-axis across Hours 1-3)",
                      choices = c("Cognitive Fatigue (1-10)" = "fatigue", "Note-Taking Intensity (1-10)" = "notes"))
        ),
        conditionalPanel(
          condition = "input.test_choice != 'anova'",
          selectInput("test_x", "X-axis variable", choices = var_choices, selected = "section")
        ),
        conditionalPanel(
          condition = "input.test_choice != 'anova'",
          selectInput("test_y", "Y-axis variable", choices = var_choices, selected = "offtask")
        )
      ),
      control_row(
        conditionalPanel(
          condition = "input.test_choice == 'lm' || input.test_choice == 'logit'",
          numericInput("test_xmin", "X-axis min", value = 1)
        ),
        conditionalPanel(
          condition = "input.test_choice == 'lm' || input.test_choice == 'logit'",
          numericInput("test_xmax", "X-axis max", value = 10)
        ),
        numericInput("test_ymin", "Y-axis min", value = 1),
        numericInput("test_ymax", "Y-axis max", value = 10)
      ),
      conditionalPanel(
        condition = "input.test_choice != 'fisher'",
        checkboxInput("show_diag", "Show assumption / diagnostic plot instead", value = FALSE)
      )
    ),
    layout_columns(
      col_widths = 12, fill = FALSE,
      plot_card(card_header("Test visualization"),
                plotOutput("test_plot", height = "420px"),
                p(textOutput("test_interp"), class = "text-muted mt-2 interp")),
      plot_card(card_header("Statistical test output"),
                verbatimTextOutput("test_output"))
    )
  ),
  
  # ---------------- TAB 4: DATA ----------------
  nav_panel(
    "Data",
    card(
      card_header("Survey responses (sort, search, filter by column, or download)"),
      DTOutput("raw_table"),
      downloadButton("dl_data", "Download data (CSV)", class = "btn-sm mt-2", style = "width: fit-content;")
    )
  )
)

# ------------------------------------------------------------------
# SERVER
# ------------------------------------------------------------------
server <- function(input, output, session) {
  
  filtered_data <- reactive({
    df <- lecture
    if (input$section != "Both") df <- df[df$section == as.numeric(input$section), ]
    df
  })
  
  # Separate filters for the Statistical Tests tab
  test_data <- reactive({
    df <- lecture
    if (input$t_section != "Both") df <- df[df$section == as.numeric(input$t_section), ]
    df
  })
  
  # RQ4 uses the same lecture-section filter
  section_only_data <- reactive({
    if (input$section == "Both") lecture else lecture[lecture$section == as.numeric(input$section), ]
  })
  
  # --- Colour presets ---
  observeEvent(input$palette, {
    if (input$palette != "Custom") {
      pal <- palettes[[input$palette]]
      updateColourInput(session, "col_thu", value = pal[1])
      updateColourInput(session, "col_fri", value = pal[2])
    }
  })
  
  # --- Summary tiles ---
  output$vb_n <- renderText(nrow(filtered_data()))
  output$vb_fatigue <- renderText(fmt_num(mean(filtered_data()$avg_fatigue, na.rm = TRUE), 2))
  output$vb_notes   <- renderText(fmt_num(mean(filtered_data()$avg_notes, na.rm = TRUE), 2))
  output$vb_review  <- renderText(fmt_num(mean(section_only_data()$review12h, na.rm = TRUE) * 100, 1, "%"))
  
  # --- Statistical Tests: smart defaults + axis limits (one shared helper) ---
  set_axis_limits <- function(choice, x, y) {
    if (choice == "anova") {
      updateNumericInput(session, "test_ymin", value = 1)
      updateNumericInput(session, "test_ymax", value = 10)
    } else if (choice == "fisher") {
      updateNumericInput(session, "test_ymin", value = 0)
      updateNumericInput(session, "test_ymax", value = 100)
    } else {
      if (!is.null(x) && x %in% names(lecture) && !is_binary(x)) {
        xr <- range(lecture[[x]], na.rm = TRUE)
        updateNumericInput(session, "test_xmin", value = floor(xr[1]))
        updateNumericInput(session, "test_xmax", value = ceiling(xr[2]))
      }
      if (!is.null(y) && y %in% names(lecture)) {
        if (is_binary(y)) {
          updateNumericInput(session, "test_ymin", value = 0)
          updateNumericInput(session, "test_ymax", value = 1)
        } else {
          yr <- range(lecture[[y]], na.rm = TRUE)
          updateNumericInput(session, "test_ymin", value = floor(yr[1]))
          updateNumericInput(session, "test_ymax", value = ceiling(yr[2]))
        }
      }
    }
  }
  
  observeEvent(input$test_choice, {
    defaults <- switch(input$test_choice,
                       ttest  = c("section", "offtask"),
                       lm     = c("avg_fatigue", "avg_notes"),
                       logit  = c("avg_fatigue", "review12h"),
                       fisher = c("section", "review12h"),
                       NULL
    )
    if (!is.null(defaults)) {
      updateSelectInput(session, "test_x", selected = defaults[1])
      updateSelectInput(session, "test_y", selected = defaults[2])
      set_axis_limits(input$test_choice, defaults[1], defaults[2])
    } else {
      set_axis_limits(input$test_choice, NULL, NULL)
    }
  })
  
  # Fires only when the user changes a variable by hand (the choice observer handles test switches)
  observeEvent(list(input$test_x, input$test_y, input$anova_var), {
    set_axis_limits(input$test_choice, input$test_x, input$test_y)
  }, ignoreInit = TRUE)
  
  # ================= RQ1 =================
  output$rq1_trend_plot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters. Try widening the filters above."))
    plot_hourly_trend(df, "fatigue", "Cognitive Fatigue (1-10)", input$rq1_ylim, input$col_thu, input$col_fri)
  })
  output$rq1_trend_interp <- renderText({
    df <- filtered_data(); validate(need(nrow(df) > 0, ""))
    interp_hourly_trend(df, "fatigue", "Cognitive Fatigue (1-10)")
  })
  output$rq1_hist_plot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters. Try widening the filters above."))
    if (input$rq1_chart == "box") {
      plot_hourly_box(df, "fatigue", "Cognitive Fatigue (1-10)", input$rq1_hour, input$rq1_ylim,
                      input$col_thu, input$col_fri)
    } else {
      plot_hourly_hist(df, "fatigue", "Cognitive Fatigue (1-10)", input$rq1_hour, input$rq1_bins,
                       input$rq1_ylim, input$section, input$col_thu, input$col_fri)
    }
  })
  output$rq1_hist_interp <- renderText({
    df <- filtered_data(); validate(need(nrow(df) > 0, ""))
    if (input$rq1_chart == "box") interp_hourly_box(df, "fatigue", "Cognitive Fatigue (1-10)", input$rq1_hour)
    else interp_hourly_hist(df, "fatigue", input$rq1_hour)
  })
  output$rq1_table <- renderTable({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters."))
    table_hourly_summary(df, "fatigue")
  })
  
  # ================= RQ2 =================
  output$rq2_trend_plot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters. Try widening the filters above."))
    plot_hourly_trend(df, "notes", "Note-Taking Intensity (1-10)", input$rq2_ylim, input$col_thu, input$col_fri)
  })
  output$rq2_trend_interp <- renderText({
    df <- filtered_data(); validate(need(nrow(df) > 0, ""))
    interp_hourly_trend(df, "notes", "Note-Taking Intensity (1-10)")
  })
  output$rq2_hist_plot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters. Try widening the filters above."))
    if (input$rq2_chart == "box") {
      plot_hourly_box(df, "notes", "Note-Taking Intensity (1-10)", input$rq2_hour, input$rq2_ylim,
                      input$col_thu, input$col_fri)
    } else {
      plot_hourly_hist(df, "notes", "Note-Taking Intensity (1-10)", input$rq2_hour, input$rq2_bins,
                       input$rq2_ylim, input$section, input$col_thu, input$col_fri)
    }
  })
  output$rq2_hist_interp <- renderText({
    df <- filtered_data(); validate(need(nrow(df) > 0, ""))
    if (input$rq2_chart == "box") interp_hourly_box(df, "notes", "Note-Taking Intensity (1-10)", input$rq2_hour)
    else interp_hourly_hist(df, "notes", input$rq2_hour)
  })
  output$rq2_table <- renderTable({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters."))
    table_hourly_summary(df, "notes")
  })
  
  # ================= RQ3 =================
  output$offtask_plot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters. Try widening the filters above."))
    base_par()
    
    if (input$offtask_plot_type == "box") {
      secs   <- sort(unique(df$section))
      groups <- lapply(secs, function(s) df$offtask[df$section == s])
      names(groups) <- ifelse(secs == 0, "Thursday", "Friday")
      boxplot(groups, col = ifelse(secs == 0, input$col_thu, input$col_fri),
              ylim = c(0, input$offtask_lim),
              main = "Non-Lecture (Off-Task) Time by Section",
              xlab = "Lecture Section", ylab = "Off-Task Time (Minutes)")
      soft_grid()
    } else {
      fill_col <- if (input$section == "1") input$col_fri else input$col_thu
      hist(df$offtask, breaks = 12, xlim = c(0, input$offtask_lim), col = fill_col, border = "white",
           main = "Distribution of Non-Lecture (Off-Task) Time",
           xlab = "Off-Task Time (Minutes)", ylab = "Number of Students")
    }
  })
  
  output$offtask_interp <- renderText({
    df <- filtered_data(); validate(need(nrow(df) > 0, ""))
    thu <- na.omit(df$offtask[df$section == 0])
    fri <- na.omit(df$offtask[df$section == 1])
    
    if (length(thu) >= 2 && length(fri) >= 2) {
      tt <- t.test(thu, fri)
      sig_text <- if (tt$p.value < 0.05) "a statistically significant difference"
      else "no strong statistical evidence of a true difference"
      paste0("Summary: Thursday students average ", round(mean(thu), 1),
             " minutes off-task compared to ", round(mean(fri), 1),
             " minutes on Friday. A two-sample t-test gives p = ", fmt_p(tt$p.value),
             ", indicating ", sig_text, " between sections (note that a few high values up to ",
             max(c(thu, fri)), " minutes pull the average upward).")
    } else {
      x <- na.omit(df$offtask)
      paste0("Summary: For the selected section (n = ", length(x),
             "), students spend an average of ", round(mean(x), 1),
             " minutes on non-lecture activities (median = ", median(x), " minutes).")
    }
  })
  
  output$offtask_table <- renderTable({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No responses match the current filters."))
    rows <- lapply(sort(unique(df$section)), function(s) {
      x <- na.omit(df$offtask[df$section == s])
      data.frame(
        Section = ifelse(s == 0, "Thursday", "Friday"),
        Students = length(x),
        `Mean (min)` = round(mean(x), 1),
        `Median (min)` = median(x),
        `SD (min)` = if (length(x) > 1) round(sd(x), 1) else NA,
        `Max (min)` = max(x),
        check.names = FALSE
      )
    })
    do.call(rbind, rows)
  })
  
  # ================= RQ4 =================
  output$review_plot <- renderPlot({
    df <- section_only_data()
    validate(need(nrow(df) > 0, "No responses available."))
    base_par()
    
    secs <- sort(unique(df$section))
    pcts <- sapply(secs, function(s) mean(df$review12h[df$section == s], na.rm = TRUE) * 100)
    bp <- barplot(pcts, names.arg = ifelse(secs == 0, "Thursday", "Friday"),
                  col = ifelse(secs == 0, input$col_thu, input$col_fri), border = "white",
                  ylim = c(0, input$review_ylim),
                  main = "Students Reviewing Material the Same Day (%)",
                  xlab = "Lecture Section", ylab = "Students Reviewing Same Day (%)")
    text(bp, pmin(pcts + 3, input$review_ylim - 3), labels = paste0(round(pcts, 1), "%"), cex = 1.1)
  })
  
  output$review_interp <- renderText({
    df <- section_only_data()
    thu <- df$review12h[df$section == 0]
    fri <- df$review12h[df$section == 1]
    
    if (length(thu) > 0 && length(fri) > 0) {
      tbl <- table(df$section, df$review12h)
      if (all(dim(tbl) == 2)) {
        ft <- fisher.test(tbl)
        paste0("Summary: ", round(mean(thu) * 100, 1), "% of Thursday students (", sum(thu), " of ", length(thu),
               ") reviewed course material the same day, compared to ", round(mean(fri) * 100, 1),
               "% of Friday students (", sum(fri), " of ", length(fri),
               "). Fisher's exact test yields p = ", fmt_p(ft$p.value),
               ", suggesting same-day reviewing is uncommon in both sections and the difference could be due to chance.")
      } else {
        paste0("Summary: ", round(mean(thu) * 100, 1), "% of Thursday students and ",
               round(mean(fri) * 100, 1), "% of Friday students reviewed the same day. ",
               "A significance test cannot be run because every student gave the same answer.")
      }
    } else {
      paste0("Summary: In this section, ", round(mean(df$review12h) * 100, 1),
             "% of students (", sum(df$review12h), " of ", nrow(df), ") reviewed course material on the same day.")
    }
  })
  
  output$review_table <- renderTable({
    df <- section_only_data()
    rows <- lapply(sort(unique(df$section)), function(s) {
      x <- df$review12h[df$section == s]
      data.frame(
        Section = ifelse(s == 0, "Thursday", "Friday"),
        `Total Students` = length(x),
        `Reviewed Same Day (Yes)` = sum(x == 1),
        `Did Not Review (No)` = sum(x == 0),
        `Same-Day Review (%)` = paste0(round(mean(x) * 100, 1), "%"),
        check.names = FALSE
      )
    })
    do.call(rbind, rows)
  })
  
  # ================= STATISTICAL TESTS =================
  output$test_plot <- renderPlot({
    df <- test_data()
    validate(need(nrow(df) > 2, "Not enough responses match the current filters."))
    base_par()
    
    # 1. Mixed ANOVA
    if (input$test_choice == "anova") {
      validate(need(length(unique(df$section)) == 2 && min(table(df$section)) >= 2,
                    "Select 'Both Sections' (with at least 2 students per section) to run the Mixed ANOVA."))
      cols <- paste0(input$anova_var, 1:3)
      
      if (input$show_diag) {
        # Residuals from the within-subject error stratum (the one that tests Hour and Section x Hour)
        res <- tryCatch({
          aov_fit <- run_mixed_anova(df, input$anova_var)$fit
          residuals(aov_fit[["id:Hour"]])
        }, error = function(e) NULL)
        validate(need(!is.null(res), "Residuals could not be computed for this subset."))
        qqnorm(res, main = wt(paste("Normal Q-Q Plot of Within-Student Residuals -", measure_label(input$anova_var))),
               pch = 19, col = input$col_thu)
        qqline(res, col = input$col_fri, lwd = 2)
      } else {
        hours <- 1:3
        calc_ci <- function(sec_val) {
          sub <- df[df$section == sec_val, ]
          means <- sapply(cols, function(c) mean(sub[[c]], na.rm = TRUE))
          ses   <- sapply(cols, function(c) sd(sub[[c]], na.rm = TRUE) / sqrt(nrow(sub)))
          list(m = means, lo = means - 1.96 * ses, hi = means + 1.96 * ses)
        }
        thu <- calc_ci(0); fri <- calc_ci(1)
        yl <- safe_lim(input$test_ymin, input$test_ymax, c(1, 10))
        
        plot(hours, thu$m, type = "b", pch = 19, lwd = 3, cex = 1.3, col = input$col_thu,
             xlim = c(0.8, 3.2), ylim = yl, xaxt = "n",
             xlab = "Lecture Hour", ylab = paste("Mean", measure_label(input$anova_var), "(+/- 95% CI)"),
             main = wt(paste("Mixed ANOVA Interaction Plot:", measure_label(input$anova_var))))
        axis(1, at = 1:3, labels = c("Hour 1", "Hour 2", "Hour 3"))
        soft_grid()
        suppressWarnings({
          arrows(hours - 0.04, thu$lo, hours - 0.04, thu$hi, angle = 90, code = 3, length = 0.07, col = input$col_thu, lwd = 2)
          lines(hours + 0.04, fri$m, type = "b", pch = 17, lwd = 3, cex = 1.3, col = input$col_fri)
          arrows(hours + 0.04, fri$lo, hours + 0.04, fri$hi, angle = 90, code = 3, length = 0.07, col = input$col_fri, lwd = 2)
        })
        legend("topleft", legend = c("Thursday (95% CI)", "Friday (95% CI)"),
               col = c(input$col_thu, input$col_fri), lwd = 3, pch = c(19, 17), bty = "n")
      }
      
      # 2. Welch t-test
    } else if (input$test_choice == "ttest") {
      validate(need(is_binary(input$test_x) && !is_binary(input$test_y),
                    "Welch's t-test needs a binary grouping variable on X (Lecture Section or Same-Day Review) and a numeric variable on Y."))
      grp <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      y   <- df[[input$test_y]]
      validate(need(nlevels(grp) == 2 && min(table(grp)) >= 2,
                    "Both X groups need at least 2 students under the current filters."))
      
      if (input$show_diag) {
        fit <- lm(y ~ grp)
        qqnorm(residuals(fit), main = wt(paste("Normal Q-Q Plot:", var_label(input$test_y), "by", var_label(input$test_x))),
               pch = 19, col = input$col_thu)
        qqline(residuals(fit), col = input$col_fri, lwd = 2)
      } else {
        yl <- safe_lim(input$test_ymin, input$test_ymax, range(y, na.rm = TRUE))
        boxplot(y ~ grp, col = c(input$col_thu, input$col_fri), ylim = yl,
                main = wt(paste("Welch t-Test:", var_label(input$test_y), "by", var_label(input$test_x))),
                xlab = var_label(input$test_x), ylab = var_label(input$test_y))
        soft_grid()
        means <- tapply(y, grp, mean, na.rm = TRUE)
        points(1:2, means, pch = 18, cex = 2, col = "white")
        points(1:2, means, pch = 5, cex = 1.6, lwd = 2, col = "black")
        legend("topright", legend = "Group Mean", pch = 5, pt.lwd = 2, bty = "n")
      }
      
      # 3. Linear regression
    } else if (input$test_choice == "lm") {
      validate(
        need(!is_binary(input$test_x) && !is_binary(input$test_y),
             "Linear Regression needs numeric variables on both X and Y."),
        need(input$test_x != input$test_y, "Choose two different variables for X and Y.")
      )
      x <- df[[input$test_x]]
      y <- df[[input$test_y]]
      fit <- lm(y ~ x)
      
      if (input$show_diag) {
        qqnorm(residuals(fit), main = wt(paste("Normal Q-Q Plot of Regression Residuals:", var_label(input$test_y), "vs.", var_label(input$test_x))),
               pch = 19, col = input$col_thu)
        qqline(residuals(fit), col = input$col_fri, lwd = 2)
      } else {
        xl <- safe_lim(input$test_xmin, input$test_xmax, range(x, na.rm = TRUE))
        yl <- safe_lim(input$test_ymin, input$test_ymax, range(y, na.rm = TRUE))
        pt_cols <- ifelse(df$section == 0, input$col_thu, input$col_fri)
        
        plot(x, y, xlim = xl, ylim = yl, pch = 19, cex = 1.3, col = adjustcolor(pt_cols, alpha.f = 0.75),
             xlab = var_label(input$test_x), ylab = var_label(input$test_y),
             main = wt(paste("Linear Regression:", var_label(input$test_y), "vs.", var_label(input$test_x))))
        soft_grid()
        abline(fit, col = "black", lwd = 2.5)
        legend("topright", legend = c("Thursday", "Friday", "Fitted Line"),
               col = c(input$col_thu, input$col_fri, "black"),
               pch = c(19, 19, NA), lty = c(NA, NA, 1), lwd = c(NA, NA, 2.5), bty = "n")
      }
      
      # 4. Logistic regression
    } else if (input$test_choice == "logit") {
      validate(need(!is_binary(input$test_x) && is_binary(input$test_y),
                    "Binary Logistic Regression needs a numeric predictor on X and a binary (0/1) outcome on Y (Same-Day Review or Lecture Section)."))
      x <- df[[input$test_x]]
      y <- df[[input$test_y]]
      validate(need(length(unique(y)) == 2,
                    "The binary Y outcome must contain both 0 and 1 under the current filters."))
      
      tmp <- data.frame(y = y, x = x)
      fit <- suppressWarnings(glm(y ~ x, data = tmp, family = binomial))
      
      if (input$show_diag) {
        plot(fitted(fit), residuals(fit, type = "deviance"), pch = 19, col = input$col_thu,
             xlab = "Predicted Probability", ylab = "Deviance Residuals",
             main = wt("Logistic Regression Diagnostic: Residuals vs. Predicted Probability"))
        abline(h = 0, col = input$col_fri, lwd = 2, lty = 2)
        soft_grid()
      } else {
        xl <- safe_lim(input$test_xmin, input$test_xmax, range(x, na.rm = TRUE))
        yl <- safe_lim(input$test_ymin, input$test_ymax, c(0, 1))
        x_grid <- seq(xl[1], xl[2], length.out = 120)
        preds  <- predict(fit, newdata = data.frame(x = x_grid), type = "response")
        
        plot(x, y, xlim = xl, ylim = yl, pch = 19, cex = 1.3, col = adjustcolor(input$col_thu, alpha.f = 0.65),
             xlab = var_label(input$test_x), ylab = paste("Probability of", var_label(input$test_y), "= 1"),
             main = wt(paste("Logistic Regression:", var_label(input$test_y), "vs.", var_label(input$test_x))))
        soft_grid()
        lines(x_grid, preds, col = input$col_fri, lwd = 3)
        legend("topright", legend = c("Observed Student", "Fitted Logistic Curve"),
               col = c(input$col_thu, input$col_fri), pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 3), bty = "n")
      }
      
      # 5. Fisher's exact test
    } else {
      validate(need(is_binary(input$test_x) && is_binary(input$test_y) && input$test_x != input$test_y,
                    "Fisher's Exact Test compares two different binary variables (Lecture Section vs. Same-Day Review)."))
      gx <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      y  <- df[[input$test_y]]
      validate(need(nlevels(gx) == 2 && length(unique(y)) == 2,
                    "Select 'Both Sections' in the filters above to run Fisher's Exact Test."))
      
      pcts <- tapply(y, gx, mean) * 100
      yl <- safe_lim(input$test_ymin, input$test_ymax, c(0, 100))
      bp <- barplot(pcts, col = c(input$col_thu, input$col_fri), border = "white", ylim = yl,
                    xlab = var_label(input$test_x), ylab = paste("% with", var_label(input$test_y), "= 1"),
                    main = wt(paste("Fisher's Exact Test:", var_label(input$test_y), "by", var_label(input$test_x))))
      text(bp, pmin(pcts + 3, yl[2] - 3), labels = paste0(round(pcts, 1), "%"), cex = 1.1)
    }
  })
  
  output$test_output <- renderPrint({
    df <- test_data()
    validate(need(nrow(df) > 2, "Not enough responses match the current filters."))
    
    if (input$test_choice == "anova") {
      validate(need(length(unique(df$section)) == 2 && min(table(df$section)) >= 2,
                    "Select 'Both Sections' in the filters above to view Mixed ANOVA output."))
      summary(run_mixed_anova(df, input$anova_var)$fit)
      
    } else if (input$test_choice == "ttest") {
      validate(need(is_binary(input$test_x) && !is_binary(input$test_y),
                    "Select a binary X and numeric Y to run Welch's t-test."))
      grp <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      y   <- df[[input$test_y]]
      validate(need(nlevels(grp) == 2 && min(table(grp)) >= 2,
                    "Both X groups need at least 2 students under the current filters."))
      t.test(y ~ grp)
      
    } else if (input$test_choice == "lm") {
      validate(need(!is_binary(input$test_x) && !is_binary(input$test_y) && input$test_x != input$test_y,
                    "Select two different numeric variables for X and Y."))
      tmp <- data.frame(Outcome = df[[input$test_y]], Predictor = df[[input$test_x]])
      print(summary(lm(Outcome ~ Predictor, data = tmp)))
      cat("\n--- Pearson Correlation ---\n")
      print(cor.test(tmp$Predictor, tmp$Outcome))
      
    } else if (input$test_choice == "logit") {
      validate(need(!is_binary(input$test_x) && is_binary(input$test_y),
                    "Select a numeric X and binary Y to run Binary Logistic Regression."))
      tmp <- data.frame(Outcome = df[[input$test_y]], Predictor = df[[input$test_x]])
      validate(need(length(unique(tmp$Outcome)) == 2,
                    "Both 0 and 1 values must be present in Y under the current filters."))
      n_events <- min(table(tmp$Outcome))
      if (n_events < 10) {
        cat("NOTE: only", n_events, "students fall in the smaller outcome group.\n",
            "Estimates can be unstable (possible separation); treat results as exploratory.\n\n")
      }
      print(summary(suppressWarnings(glm(Outcome ~ Predictor, data = tmp, family = binomial))))
      
    } else {
      validate(need(is_binary(input$test_x) && is_binary(input$test_y) && input$test_x != input$test_y,
                    "Select two different binary variables for X and Y."))
      gx <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      gy <- droplevels(bin_factor(input$test_y, df[[input$test_y]]))
      validate(need(nlevels(gx) == 2 && nlevels(gy) == 2,
                    "Select 'Both Sections' in the filters above."))
      tbl <- table(X = gx, Y = gy)
      print(tbl)
      cat("\n")
      fisher.test(tbl)
    }
  })
  
  output$test_interp <- renderText({
    df <- test_data()
    if (nrow(df) <= 2) return("")
    
    if (input$test_choice == "anova") {
      if (length(unique(df$section)) != 2 || min(table(df$section)) < 2) return("")
      p <- tryCatch(anova_pvals(run_mixed_anova(df, input$anova_var)$fit), error = function(e) NULL)
      if (is.null(p)) return("")
      lab <- tolower(measure_label(input$anova_var))
      paste0(
        "Summary: The error bars are 95% confidence intervals around each hour's average. ",
        "Across hours, ", lab, if (p["hour"] < 0.05) " changes significantly" else " shows no clear change",
        " (p = ", fmt_p(p["hour"]), "). Thursday and Friday ",
        if (p["inter"] < 0.05) "follow different trajectories" else "follow similar trajectories",
        " (interaction p = ", fmt_p(p["inter"]), "), and overall levels ",
        if (p["section"] < 0.05) "differ between sections" else "do not clearly differ between sections",
        " (p = ", fmt_p(p["section"]), ")."
      )
      
    } else if (input$test_choice == "ttest") {
      if (!is_binary(input$test_x) || is_binary(input$test_y)) return("")
      grp <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      y   <- df[[input$test_y]]
      if (nlevels(grp) != 2 || min(table(grp)) < 2) return("")
      tt <- t.test(y ~ grp)
      lvls <- levels(grp)
      sig <- if (tt$p.value < 0.05) "a statistically significant difference" else "no strong statistical evidence of a difference"
      paste0("Summary: Mean ", tolower(var_label(input$test_y)), " is ",
             round(tt$estimate[1], 2), " for ", lvls[1], " vs. ", round(tt$estimate[2], 2), " for ", lvls[2],
             " (p = ", fmt_p(tt$p.value), "), showing ", sig, " between the two groups.")
      
    } else if (input$test_choice == "lm") {
      if (is_binary(input$test_x) || is_binary(input$test_y) || input$test_x == input$test_y) return("")
      ct <- cor.test(df[[input$test_x]], df[[input$test_y]])
      dir <- if (ct$estimate > 0) "positive" else "negative"
      sig <- if (ct$p.value < 0.05) "statistically significant" else "not statistically significant"
      paste0("Summary: There is a ", dir, " correlation (r = ", round(ct$estimate, 2),
             ", p = ", fmt_p(ct$p.value), ") between ", tolower(var_label(input$test_x)), " and ",
             tolower(var_label(input$test_y)), ", which is ", sig, " at the 5% level.")
      
    } else if (input$test_choice == "logit") {
      if (is_binary(input$test_x) || !is_binary(input$test_y)) return("")
      if (length(unique(df[[input$test_y]])) != 2) return("")
      fit <- suppressWarnings(glm(df[[input$test_y]] ~ df[[input$test_x]], family = binomial))
      coefs <- summary(fit)$coefficients
      dir <- if (coefs[2, 1] > 0) "higher" else "lower"
      n_events <- min(table(df[[input$test_y]]))
      caution <- if (n_events < 10) {
        paste0(" Only ", n_events, " students are in the smaller outcome group, so treat this as exploratory.")
      } else ""
      paste0("Summary: Higher ", tolower(var_label(input$test_x)), " is associated with a ", dir,
             " predicted probability of ", tolower(var_label(input$test_y)), " = 1 (p = ", fmt_p(coefs[2, 4]), ").", caution)
      
    } else {
      if (!is_binary(input$test_x) || !is_binary(input$test_y) || input$test_x == input$test_y) return("")
      gx <- droplevels(bin_factor(input$test_x, df[[input$test_x]]))
      gy <- droplevels(bin_factor(input$test_y, df[[input$test_y]]))
      if (nlevels(gx) != 2 || nlevels(gy) != 2) return("")
      ft <- fisher.test(table(gx, gy))
      sig <- if (ft$p.value < 0.05) "a statistically significant association" else "no statistically significant association"
      paste0("Summary: Fisher's exact test yields p = ", fmt_p(ft$p.value),
             ", indicating ", sig, " between ", tolower(var_label(input$test_x)), " and ",
             tolower(var_label(input$test_y)), ".")
    }
  })
  
  # ================= DATA TABLE =================
  display_data <- reactive({
    df <- lecture
    data.frame(
      Section = df$section_label,
      `Off-Task (min)` = df$offtask,
      `Fatigue Hr 1` = df$fatigue1, `Fatigue Hr 2` = df$fatigue2, `Fatigue Hr 3` = df$fatigue3,
      `Notes Hr 1` = df$notes1, `Notes Hr 2` = df$notes2, `Notes Hr 3` = df$notes3,
      `Same-Day Review` = df$review_label,
      check.names = FALSE
    )
  })
  
  output$raw_table <- renderDT({
    datatable(display_data(), rownames = FALSE, filter = "top",
              options = list(pageLength = 10, scrollX = TRUE, dom = "frtip"))
  })
  
  output$dl_data <- downloadHandler(
    filename = function() paste0("lecture_survey_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(display_data(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)