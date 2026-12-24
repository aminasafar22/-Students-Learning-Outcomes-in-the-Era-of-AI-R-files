library(shiny)
library(bslib)
library(ggplot2)

students <- read.csv("data1.csv")

purpose_colours <- c("Concept Understanding" = "#8FD3B6",
                     "Summarization" = "#9EC5F0",
                     "Not Used" = "#C9B6E4",
                     "Direct Assignment Solving" = "#F7B7A3")
ink      <- "#3E3A5C"
accent   <- "#A98FD6"
fill_hist <- "#C9B6E4"


factors <- c("Study hours per day" = "Study_Hours_Per_Day",
             "AI tool hours" = "AI_Tools_Usage_Hours",
             "Attendance (%)" = "Attendance_Percentage",
             "Previous GPA" = "Previous_GPA",
             "Sleep hours per night" = "Sleep_Hours_Per_Night")

ui <- page_sidebar(
  theme = bs_theme(bootswatch = "minty"),
  title = "Students' performance in the era of AI",

  sidebar = sidebar(
    checkboxGroupInput("purpose", "AI usage purpose",
                       choices = names(purpose_colours),
                       selected = names(purpose_colours)),
    sliderInput("study_hours", "Study hours per day",
                min = 0, max = 12, value = c(0, 12), step = 0.5),
    sliderInput("attendance", "Attendance (%)",
                min = 40, max = 100, value = c(40, 100), step = 1),
    sliderInput("gpa", "Previous GPA",
                min = 2, max = 4, value = c(2, 4), step = 0.1),
    actionButton("reset", "Reset filters")
  ),

  layout_columns(
    col_widths = c(3, 3, 3, 3),
    value_box("Students", textOutput("n_students"), theme = "primary"),
    value_box("Average exam score", textOutput("avg_score"), theme = "success"),
    value_box("Average study hours", textOutput("avg_study"), theme = "info"),
    value_box("Using AI", textOutput("pct_ai"), theme = "warning")
  ),

  navset_card_tab(
    nav_panel("Overview",
      layout_columns(
        col_widths = c(6, 6, 6, 6),
        card(card_header("Exam score distribution"), plotOutput("hist", height = "300px")),
        card(card_header("Students by AI purpose"), plotOutput("bars", height = "300px")),
        card(card_header("Exam score by AI purpose"), plotOutput("boxes", height = "300px")),
        card(card_header("Summary by AI purpose"), tableOutput("summary"))
      )
    ),
    nav_panel("Factors",
      layout_columns(
        col_widths = c(7, 5, 12),
        card(card_header("Factor vs exam score"),
             selectInput("factor", "Factor", choices = factors),
             plotOutput("scatter")),
        card(card_header("Correlations"), plotOutput("cor_plot", height = "480px")),
        card(card_header("Study time and score, by AI purpose"), plotOutput("trends"))
      )
    ),
    nav_panel("Model",
      card(
        card_header("Linear regression: change in exam score"),
        plotOutput("coef_plot"),
        textOutput("model_text"),
        p("Each value holds the other factors fixed. These are associations, not proof of cause.")
      )
    ),
    nav_panel("Data",
      downloadButton("download", "Download filtered rows"),
      tableOutput("table")
    )
  )
)

server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateCheckboxGroupInput(session, "purpose", selected = names(purpose_colours))
    updateSliderInput(session, "study_hours", value = c(0, 12))
    updateSliderInput(session, "attendance", value = c(40, 100))
    updateSliderInput(session, "gpa", value = c(2, 4))
  })

  filtered <- reactive({
    req(input$purpose)
    d <- students
    d <- d[d$AI_Usage_Purpose %in% input$purpose &
             d$Study_Hours_Per_Day >= input$study_hours[1] &
             d$Study_Hours_Per_Day <= input$study_hours[2] &
             d$Attendance_Percentage >= input$attendance[1] &
             d$Attendance_Percentage <= input$attendance[2] &
             d$Previous_GPA >= input$gpa[1] &
             d$Previous_GPA <= input$gpa[2], ]
    req(nrow(d) >= 10)
    d
  })

  # Value boxes 
  output$n_students <- renderText(nrow(filtered()))
  output$avg_score  <- renderText(round(mean(filtered()$Final_Exam_Score), 1))
  output$avg_study  <- renderText(round(mean(filtered()$Study_Hours_Per_Day), 1))
  output$pct_ai     <- renderText(
    paste0(round(100 * mean(filtered()$AI_Usage_Purpose != "Not Used")), "%")
  )

  #  Overview 
  output$hist <- renderPlot({
    ggplot(filtered(), aes(Final_Exam_Score)) +
      geom_histogram(bins = 30, fill = "#8FD3B6", colour = "white") +
      labs(x = "Final exam score", y = "Students") +
      theme_minimal(base_size = 14)
  })

  output$bars <- renderPlot({
    ggplot(filtered(), aes(y = reorder(AI_Usage_Purpose, AI_Usage_Purpose, length),
                           fill = AI_Usage_Purpose)) +
      geom_bar(show.legend = FALSE) +
      scale_fill_manual(values = purpose_colours) +
      labs(x = "Students", y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$boxes <- renderPlot({
    ggplot(filtered(), aes(Final_Exam_Score,
                           reorder(AI_Usage_Purpose, Final_Exam_Score, median),
                           fill = AI_Usage_Purpose)) +
      geom_boxplot(show.legend = FALSE) +
      scale_fill_manual(values = purpose_colours) +
      labs(x = "Final exam score", y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$summary <- renderTable({
    d <- filtered()
    counts <- table(d$AI_Usage_Purpose)
    data.frame(
      Purpose = names(counts),
      Students = as.vector(counts),
      Mean_score = as.vector(tapply(d$Final_Exam_Score, d$AI_Usage_Purpose, mean)),
      Median_score = as.vector(tapply(d$Final_Exam_Score, d$AI_Usage_Purpose, median)),
      Study_hours = as.vector(tapply(d$Study_Hours_Per_Day, d$AI_Usage_Purpose, mean))
    )
  }, digits = 1)

  # ---- Factors ----
  output$scatter <- renderPlot({
    ggplot(filtered(), aes(.data[[input$factor]], Final_Exam_Score)) +
      geom_point(aes(colour = AI_Usage_Purpose), alpha = 0.4) +
      geom_smooth(method = "lm", formula = y ~ x, colour = "black") +
      scale_colour_manual(values = purpose_colours) +
      labs(x = names(factors)[factors == input$factor],
           y = "Final exam score", colour = "AI use") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom") +
      guides(colour = guide_legend(nrow = 2))
  })

  output$cor_plot <- renderPlot({
    num <- filtered()[, c(unname(factors), "Final_Exam_Score")]
    req(all(sapply(num, sd) > 0))
    m <- cor(num)
    short <- c("Study", "AI hours", "Attendance", "GPA", "Sleep", "Score")
    dimnames(m) <- list(short, short)
    ggplot(as.data.frame(as.table(m)), aes(Var1, Var2, fill = Freq)) +
      geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%.2f", Freq))) +
      scale_fill_gradient2(low = "#F7B7A3", mid = "white", high = "#8FD3B6",
                           limits = c(-1, 1), guide = "none") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 35, hjust = 1))
  })

  output$trends <- renderPlot({
    ggplot(filtered(), aes(Study_Hours_Per_Day, Final_Exam_Score, colour = AI_Usage_Purpose)) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
      scale_colour_manual(values = purpose_colours) +
      labs(x = "Study hours per day", y = "Predicted exam score", colour = "AI use") +
      theme_minimal(base_size = 14)
  })

  # ---- Model ----
  model <- reactive({
    d <- filtered()
    req(nrow(d) >= 30)
    f <- Final_Exam_Score ~ Study_Hours_Per_Day + I(Attendance_Percentage / 10) +
      AI_Tools_Usage_Hours + Sleep_Hours_Per_Night + Previous_GPA
    if (length(unique(d$AI_Usage_Purpose)) > 1) f <- update(f, . ~ . + AI_Usage_Purpose)
    lm(f, data = d)
  })

  output$coef_plot <- renderPlot({
    ci <- confint(model())
    res <- data.frame(term = names(coef(model())), est = coef(model()),
                      low = ci[, 1], high = ci[, 2])
    res <- na.omit(res[res$term != "(Intercept)", ])
    res$term <- sub("AI_Usage_Purpose", "Purpose: ", res$term)
    res$term <- sub("I(Attendance_Percentage/10)", "Attendance (+10 points)",
                    res$term, fixed = TRUE)
    ggplot(res, aes(est, reorder(term, est))) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      geom_col(fill = "#8FD3B6", alpha = 0.7) +
      geom_errorbar(aes(xmin = low, xmax = high), width = 0.3) +
      labs(x = "Change in exam score (points)", y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$model_text <- renderText({
    note <- ""
    used <- sort(unique(filtered()$AI_Usage_Purpose))
    if (length(used) > 1) note <- paste0(" AI purposes are compared with ", used[1], ".")
    paste0("R-squared = ", round(summary(model())$r.squared, 2),
           " on ", nrow(filtered()), " students.", note)
  })

  # ---- Data ----
  output$table <- renderTable(head(filtered(), 100), digits = 2)

  output$download <- downloadHandler(
    filename = "filtered_students.csv",
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
