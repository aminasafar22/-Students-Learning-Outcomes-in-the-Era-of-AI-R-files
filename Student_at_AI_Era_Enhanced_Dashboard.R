# Students' Performance in the Era of AI - Shiny dashboard
library(shiny)
library(ggplot2)
library(dplyr)
library(readr)

df <- read_csv("/home/bouchra/R/data1.csv")

purposes <- c("Concept Understanding", "Summarization",
              "Not Used", "Direct Assignment Solving")
df$AI_Usage_Purpose <- factor(df$AI_Usage_Purpose, levels = purposes)

pal <- c("Concept Understanding"     = "#8FD3B6",
         "Summarization"             = "#9EC5F0",
         "Not Used"                  = "#C9B6E4",
         "Direct Assignment Solving" = "#F7B7A3")
ink <- "#3E3A5C"

theme_dash <- function() {
  theme_minimal(base_size = 12) +
    theme(text = element_text(colour = ink),
          axis.text = element_text(colour = ink),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#EEEAF6"),
          strip.text = element_text(face = "bold", colour = ink),
          legend.position = "bottom",
          legend.title = element_blank())
}

factors <- c("Study hours per day"   = "Study_Hours_Per_Day",
             "AI tool hours"         = "AI_Tools_Usage_Hours",
             "Attendance (%)"        = "Attendance_Percentage",
             "Previous GPA"          = "Previous_GPA",
             "Sleep hours per night" = "Sleep_Hours_Per_Night")

kpi <- function(id, label, colour) {
  div(class = "kpi", style = paste0("background:", colour),
      div(class = "kpi-label", label),
      div(class = "kpi-value", textOutput(id, inline = TRUE)))
}

panel <- function(title, width, ...) {
  column(width, div(class = "box", h4(title), ...))
}

range_slider <- function(id, label, x, step) {
  lo <- floor(min(x) / step) * step
  hi <- ceiling(max(x) / step) * step
  sliderInput(id, label, min = lo, max = hi, value = c(lo, hi), step = step)
}

css <- "
body { background:#F6F4FB; color:#3E3A5C; font-family:'Segoe UI',Helvetica,Arial,sans-serif; }
.container-fluid { padding:0; }
.topbar { background:linear-gradient(90deg,#C9B6E4,#9EC5F0,#8FD3B6); padding:14px 24px; }
.topbar h3 { margin:0; font-weight:800; color:#2F2B4A; }
.layout { display:flex; align-items:flex-start; gap:16px; padding:16px; }
.side { width:250px; flex-shrink:0; }
.main { flex:1; min-width:0; }
.box { background:#fff; border-radius:14px; padding:12px 16px; margin-bottom:16px;
       box-shadow:0 4px 14px rgba(110,90,160,.10); }
.box h4 { margin:2px 0 10px; font-weight:700; font-size:15px; }
.kpis { display:flex; gap:16px; margin-bottom:16px; }
.kpi { flex:1; border-radius:14px; padding:12px 18px; }
.kpi-label { font-size:13px; }
.kpi-value { font-size:28px; font-weight:800; }
.nav-pills { margin-bottom:14px; }
.nav-pills>li>a { color:#3E3A5C; border-radius:20px; background:#fff; margin-right:4px; }
.nav-pills>li.active>a, .nav-pills>li.active>a:hover, .nav-pills>li.active>a:focus {
  background:#C9B6E4; color:#2F2B4A; font-weight:700; }
.irs--shiny .irs-bar, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to {
  background:#A98FD6; border-color:#A98FD6; }
table { width:100%; }
.hint { font-size:12px; color:#6D688C; margin:0; }
@media (max-width:900px) { .layout { display:block; } .side { width:100%; } .kpis { flex-wrap:wrap; } }
"

ui <- fluidPage(
  title = "Students and AI - Dashboard",
  tags$head(tags$style(HTML(css))),
  div(class = "topbar", h3("Students' Performance in the Era of AI")),
  div(class = "layout",
      
      div(class = "side",
          div(class = "box",
              h4("Filters"),
              checkboxGroupInput("purpose", "AI usage purpose",
                                 choices = purposes, selected = purposes),
              range_slider("study", "Study hours per day", df$Study_Hours_Per_Day, 0.5),
              range_slider("attend", "Attendance (%)", df$Attendance_Percentage, 1),
              range_slider("gpa", "Previous GPA", df$Previous_GPA, 0.1),
              actionButton("reset", "Reset filters", width = "100%"))),
      
      div(class = "main",
          div(class = "kpis",
              kpi("k_n", "Students", "#E6DDF6"),
              kpi("k_score", "Average exam score", "#D5F0E4"),
              kpi("k_study", "Average study hours", "#DCEBFB"),
              kpi("k_ai", "Using AI", "#FDE3DA")),
          
          tabsetPanel(type = "pills",
                      tabPanel("Overview",
                               fluidRow(
                                 panel("Exam score distribution", 6, plotOutput("p_score", height = 250)),
                                 panel("Students by AI purpose", 6, plotOutput("p_count", height = 250))),
                               fluidRow(
                                 panel("Exam score by AI purpose", 6, plotOutput("p_box", height = 250)),
                                 panel("Summary by AI purpose", 6,
                                       div(style = "height:250px; overflow:auto", tableOutput("t_purpose"))))),
                      
                      tabPanel("Factors",
                               fluidRow(
                                 panel("Factor vs exam score", 7,
                                       selectInput("factor", NULL, choices = factors),
                                       plotOutput("p_factor", height = 330)),
                                 panel("Correlations", 5, plotOutput("p_cor", height = 379))),
                               fluidRow(
                                 panel("Study time and score, by AI purpose", 12,
                                       plotOutput("p_inter", height = 280)))),
                      
                      tabPanel("Model",
                               fluidRow(
                                 panel("Linear regression: change in exam score", 12,
                                       plotOutput("p_coef", height = 340),
                                       textOutput("t_model"),
                                       p(class = "hint",
                                         "Each value holds the other factors fixed. Units differ between rows. ",
                                         "These are associations, not proof of cause.")))),
                      
                      tabPanel("Data",
                               fluidRow(
                                 panel("Filtered data (first 100 rows)", 12,
                                       downloadButton("download", "Download all filtered rows"),
                                       div(style = "overflow:auto; max-height:420px", tableOutput("t_data")))))
          )
      )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$reset, {
    updateCheckboxGroupInput(session, "purpose", selected = purposes)
    for (s in list(c("study", "Study_Hours_Per_Day", 0.5),
                   c("attend", "Attendance_Percentage", 1),
                   c("gpa", "Previous_GPA", 0.1))) {
      x <- df[[s[2]]]; step <- as.numeric(s[3])
      updateSliderInput(session, s[1], value = c(floor(min(x) / step) * step,
                                                 ceiling(max(x) / step) * step))
    }
  })
  
  data <- reactive({
    inside <- function(x, r) x >= r[1] - 1e-8 & x <= r[2] + 1e-8
    d <- df[df$AI_Usage_Purpose %in% input$purpose &
              inside(df$Study_Hours_Per_Day, input$study) &
              inside(df$Attendance_Percentage, input$attend) &
              inside(df$Previous_GPA, input$gpa), ]
    validate(need(nrow(d) >= 10, "Fewer than 10 students match. Widen the filters."))
    d
  })
  
  summary_tbl <- reactive({
    data() %>%
      group_by(AI_Usage_Purpose) %>%
      summarise(Students = n(),
                Mean = mean(Final_Exam_Score),
                Median = median(Final_Exam_Score),
                Study = mean(Study_Hours_Per_Day), .groups = "drop")
  })
  
  output$k_n     <- renderText(format(nrow(data()), big.mark = ","))
  output$k_score <- renderText(sprintf("%.1f", mean(data()$Final_Exam_Score)))
  output$k_study <- renderText(sprintf("%.1f h", mean(data()$Study_Hours_Per_Day)))
  output$k_ai    <- renderText(sprintf("%.0f%%", 100 * mean(data()$AI_Usage_Purpose != "Not Used")))
  
  output$p_score <- renderPlot(res = 96, {
    ggplot(data(), aes(Final_Exam_Score)) +
      geom_histogram(bins = 30, fill = "#C9B6E4", colour = "white") +
      geom_vline(xintercept = mean(data()$Final_Exam_Score), colour = "#E5816A",
                 linetype = "dashed", linewidth = 1) +
      labs(x = "Final exam score", y = "Students") + theme_dash()
  })
  
  output$p_count <- renderPlot(res = 96, {
    ggplot(summary_tbl(), aes(reorder(AI_Usage_Purpose, Students), Students,
                              fill = AI_Usage_Purpose)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = Students), hjust = -0.15, colour = ink) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      scale_fill_manual(values = pal, guide = "none") +
      labs(x = NULL, y = "Students") + theme_dash()
  })
  
  output$p_box <- renderPlot(res = 96, {
    ggplot(data(), aes(AI_Usage_Purpose, Final_Exam_Score, fill = AI_Usage_Purpose)) +
      geom_boxplot(width = 0.6, colour = ink, outlier.alpha = 0.3) +
      scale_x_discrete(labels = function(x) gsub(" ", "\n", x)) +
      scale_fill_manual(values = pal, guide = "none") +
      labs(x = NULL, y = "Final exam score") + theme_dash()
  })
  
  output$t_purpose <- renderTable({
    summary_tbl() %>%
      transmute(`AI purpose` = as.character(AI_Usage_Purpose), Students,
                `Mean score` = Mean, `Median score` = Median, `Study hours` = Study)
  }, digits = 1)
  
  output$p_factor <- renderPlot(res = 96, {
    ggplot(data(), aes(.data[[input$factor]], Final_Exam_Score, colour = AI_Usage_Purpose)) +
      geom_point(alpha = 0.45, size = 1) +
      geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, colour = ink) +
      scale_colour_manual(values = pal) +
      guides(colour = guide_legend(nrow = 2, override.aes = list(alpha = 1, size = 3, fill = NA))) +
      labs(x = names(factors)[factors == input$factor], y = "Final exam score") +
      theme_dash()
  })
  
  output$p_cor <- renderPlot(res = 96, {
    num <- data()[sapply(data(), is.numeric)]
    validate(need(all(sapply(num, sd) > 0), "A variable is constant for this selection."))
    m <- round(cor(num), 2) + 0
    short <- c("Study", "Attend.", "AI hours", "Sleep", "GPA", "Score")
    dimnames(m) <- list(short, short)
    ggplot(as.data.frame(as.table(m)), aes(Var1, Var2, fill = Freq)) +
      geom_tile(colour = "white", linewidth = 1.5) +
      geom_text(aes(label = sprintf("%.2f", Freq)), colour = ink, size = 3.3) +
      scale_fill_gradient2(low = "#F7B7A3", mid = "#FAF8FE", high = "#A98FD6",
                           limits = c(-1, 1), guide = "none") +
      scale_y_discrete(limits = rev) +
      labs(x = NULL, y = NULL) + theme_dash() +
      theme(panel.grid.major = element_blank(),
            axis.text.x = element_text(angle = 35, hjust = 1))
  })
  
  output$p_inter <- renderPlot(res = 96, {
    ggplot(data(), aes(Study_Hours_Per_Day, Final_Exam_Score, colour = AI_Usage_Purpose)) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.4) +
      scale_colour_manual(values = pal) +
      labs(x = "Study hours per day", y = "Predicted exam score") + theme_dash()
  })
  
  model <- reactive({
    d <- droplevels(data())
    rhs <- c("Study_Hours_Per_Day", "I(Attendance_Percentage / 10)", "AI_Tools_Usage_Hours",
             "Sleep_Hours_Per_Night", "Previous_GPA")
    if (nlevels(d$AI_Usage_Purpose) > 1) rhs <- c(rhs, "AI_Usage_Purpose")
    validate(need(nrow(d) >= 30, "The model needs at least 30 students."))
    lm(reformulate(rhs, "Final_Exam_Score"), data = d)
  })
  
  output$p_coef <- renderPlot(res = 96, {
    s <- summary(model())$coefficients
    s <- s[rownames(s) != "(Intercept)", , drop = FALSE]
    term <- rownames(s)
    term <- recode(term,
                   "Study_Hours_Per_Day" = "Study hours (+1 h/day)",
                   "I(Attendance_Percentage/10)" = "Attendance (+10 points)",
                   "AI_Tools_Usage_Hours" = "AI tool hours (+1 h)",
                   "Sleep_Hours_Per_Night" = "Sleep (+1 h/night)",
                   "Previous_GPA" = "Previous GPA (+1 point)")
    term <- sub("^AI_Usage_Purpose", "Purpose: ", term)
    res <- data.frame(term = term, est = s[, 1],
                      low = s[, 1] - 1.96 * s[, 2], high = s[, 1] + 1.96 * s[, 2])
    ggplot(res, aes(est, reorder(term, est), colour = est > 0)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
      geom_segment(aes(x = 0, xend = est, yend = reorder(term, est)), linewidth = 5,
                   alpha = 0.6) +
      geom_errorbar(aes(xmin = low, xmax = high), width = 0.3, colour = ink) +
      geom_text(aes(x = ifelse(est > 0, high, low), label = sprintf("%+.2f", est),
                    hjust = ifelse(est > 0, -0.3, 1.3)), colour = ink) +
      scale_x_continuous(expand = expansion(mult = 0.18)) +
      scale_colour_manual(values = c("TRUE" = "#6FC3A2", "FALSE" = "#EE9A82"),
                          guide = "none") +
      labs(x = "Change in exam score (points)", y = NULL) + theme_dash()
  })
  
  output$t_model <- renderText({
    d <- droplevels(data())
    base <- if (nlevels(d$AI_Usage_Purpose) > 1)
      paste0(" AI purposes are compared with ", levels(d$AI_Usage_Purpose)[1], ".") else ""
    sprintf("R-squared = %.2f on %d students.%s", summary(model())$r.squared, nrow(d), base)
  })
  
  output$t_data <- renderTable(head(data(), 100), digits = 2)
  
  output$download <- downloadHandler(
    filename = "filtered_students.csv",
    content = function(file) write.csv(data(), file, row.names = FALSE))
}

shinyApp(ui, server)