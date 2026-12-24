# =====================================================================
# Data Visualization E26 - "Why do students drop out?"  Shiny dashboard
#
# Run:   shiny::runApp("dashboard")   (or open app.R in RStudio, Run App)
# Needs: install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr",
#                           "ggplot2", "plotly", "scales", "DT", "forcats"))
#
# Data:  data/students_clean.csv, written by 01_load_clean_first_graphs.R
# D3:    www/student_flow.js (custom graph) + www/d3.min.js (D3 v7)
# Report: put the final PDF at www/report.pdf; the Manual tab serves it.
# =====================================================================

library(shiny)
library(bslib)
library(plotly)    # load before dplyr so dplyr::filter is not masked
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(scales)
library(DT)

# ---------------------------------------------------------------------
# 1. Data (the CSV loses factor order, so set it again here)
# ---------------------------------------------------------------------
edu_levels <- c("Primary or less", "Basic / incomplete secondary", "Secondary",
                "Post-secondary / technical", "Higher education")

students <- read_csv("data/students_clean.csv", show_col_types = FALSE) |>
  mutate(
    id         = row_number(),
    outcome    = factor(outcome, levels = c("Dropout", "Enrolled", "Graduate")),
    age_group  = factor(age_group, levels = c("17-20", "21-25", "26-35", "36+")),
    mother_edu = factor(mother_edu, levels = edu_levels),
    father_edu = factor(father_edu, levels = edu_levels),
    course     = factor(course),
    sem2_pass_rate = if_else(sem2_enrolled > 0, sem2_approved / sem2_enrolled, NA_real_),
    # Stages for the D3 flow graph
    fees_stage = if_else(fees_up_to_date == "Yes", "Fees paid", "Fees not paid"),
    sem1_stage = case_when(sem1_approved == 0 ~ "No unit passed",
                           sem1_approved < sem1_enrolled ~ "Some units passed",
                           TRUE ~ "All units passed"),
    sem2_stage = case_when(sem2_approved == 0 ~ "No unit passed",
                           sem2_approved < sem2_enrolled ~ "Some units passed",
                           TRUE ~ "All units passed")
  )

# One colour scheme for the outcome everywhere (Okabe-Ito, colour-blind safe)
outcome_cols <- c(Dropout = "#D55E00", Enrolled = "#E69F00", Graduate = "#0072B2")
risk_cols    <- c(`Comparison group` = "grey65", `Financial risk group` = "#D55E00")

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"),
                  panel.grid.minor = element_blank(),
                  legend.position = "top"))

# ggplotly with the same clean look on every graph
as_plotly <- function(p, tooltip = "text", legend = TRUE) {
  ggplotly(p, tooltip = tooltip) |>
    layout(legend = list(orientation = "h", x = 0, y = 1.08),
           showlegend = legend,
           margin = list(t = 40)) |>
    config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("lasso2d", "autoScale2d", "toggleSpikelines"))
}

pct <- function(x) percent(x, accuracy = 1)

# ---------------------------------------------------------------------
# 2. UI
# ---------------------------------------------------------------------
finding <- function(...) p(class = "lead fs-6 mb-2", ...)

graph_card <- function(title, output, note = NULL, height = "450px", q = NULL, controls = NULL) {
  card(full_screen = TRUE,
       card_header(if (!is.null(q)) span(class = "badge bg-secondary me-2", q), title),
       controls,
       output,
       if (!is.null(note)) card_footer(class = "small text-muted", note),
       height = height)
}

sidebar_filters <- sidebar(
  title = "Filters",
  width = 270,
  selectizeInput("course", "Course", choices = levels(students$course),
                 multiple = TRUE,
                 options = list(placeholder = "All courses")),
  checkboxGroupInput("gender", "Gender", c("Female", "Male"),
                     selected = c("Female", "Male"), inline = TRUE),
  checkboxGroupInput("attendance", "Attendance", c("Daytime", "Evening"),
                     selected = c("Daytime", "Evening"), inline = TRUE),
  checkboxGroupInput("age_group", "Age at enrolment", levels(students$age_group),
                     selected = levels(students$age_group), inline = TRUE),
  actionButton("reset", "Reset filters", class = "btn-outline-secondary btn-sm"),
  hr(),
  textOutput("n_selected", container = function(...) p(class = "small text-muted", ...))
)

ui <- page_navbar(
  title = "Why do students drop out?",
  # Navbar colour is set in www/styles.css (the old bg argument is deprecated in bslib 0.9)
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#0072B2",
                   base_font = font_collection("Segoe UI", "Helvetica", "Arial", "sans-serif")),
  sidebar = sidebar_filters,
  fillable = FALSE,
  header = tags$head(
    tags$script(src = "d3.min.js"),
    tags$script(src = "student_flow.js"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),

  # ---- Overview --------------------------------------------------------
  nav_panel(
    "Overview",
    layout_columns(
      fill = FALSE,
      value_box("Students", textOutput("kpi_n"), theme = "light"),
      value_box("Dropout rate", textOutput("kpi_dropout"),
                theme = value_box_theme(bg = "#D55E00", fg = "white")),
      value_box("Still enrolled", textOutput("kpi_enrolled"), theme = "light"),
      value_box("Graduated", textOutput("kpi_graduate"),
                theme = value_box_theme(bg = "#0072B2", fg = "white"))
    ),
    card(
      card_header("Context"),
      p(HTML("The data come from one public higher-education institution in <b>Portugal</b>."),
        "Unlike in Denmark, students there pay a yearly tuition fee and there is no universal study grant like the Danish SU,",
        "only needs-based scholarships, so scholarships, debt and unpaid fees are part of the story. The results describe this institution",
        "and should not be read as true for every country.")
    ),
    card(
      card_header("About this dashboard"),
      p("4,424 students at a Portuguese higher-education institution, enrolled from",
        "2008/09 to 2018/19 (UCI dataset 697). Each tab answers one question.",
        "Use the filters on the left: every graph updates."),
      tags$ol(
        tags$li(strong("Q1 Courses:"), " which courses have the highest dropout rate?"),
        tags$li(strong("Q2 Early warning:"), " is first-semester performance a warning sign?"),
        tags$li(strong("Q3 Money:"), " do debt, unpaid fees and no scholarship matter?"),
        tags$li(strong("Q4 Background:"), " do age, gender and parents' education matter?"),
        tags$li(strong("Q5 Economy:"), " does unemployment at enrolment affect dropout?")
      )
    )
  ),

  # ---- Q1 --------------------------------------------------------------
  nav_panel(
    "Q1 Courses",
    finding("Dropout ranges from about 15% to 67% between courses. Small courses vary most."),
    graph_card("Graph 1. Final outcome by course, sorted by dropout rate",
               plotlyOutput("g1_course", height = "520px"), height = "680px", q = "Q1",
               controls = radioButtons("g1_view", NULL, inline = TRUE,
                                       c("Share of each outcome" = "share",
                                         "Dropout rate: difference from the average" = "deviation")),
               note = "Shares, not counts, so small and large courses compare fairly. The dashed line / zero line is the average dropout rate of the selected students."),
    graph_card("Graph 2. Dropout rate by course and age when enrolling",
               plotlyOutput("g2_heatmap", height = "520px"), height = "620px", q = "Q1 + Q4",
               note = "Cells with fewer than 10 students are left blank: their rate is too uncertain.")
  ),

  # ---- Q2 --------------------------------------------------------------
  nav_panel(
    "Q2 Early warning",
    finding("Students who pass no unit in semester 1 mostly drop out. The signal is visible in the first months."),
    layout_columns(
      col_widths = c(6, 6),
      graph_card("Graph 3. Semester 1 vs semester 2 average grade",
                 plotlyOutput("g3_scatter"), height = "520px", q = "Q2",
                 controls = checkboxInput("g3_split", "One panel per outcome (compare the trends)", FALSE),
                 note = "Students with a graded unit in both semesters. Lines = linear trend per outcome; dashed = same grade in both semesters. Drag to zoom, double-click to reset."),
      graph_card("Graph 4. Dropout rate by units passed in semester 1",
                 plotlyOutput("g4_units"), height = "520px", q = "Q2",
                 note = "Dot size = number of students. 10 or more units are grouped.")
    ),
    graph_card("Graph 5 (animated). Students move from semester 1 to semester 2",
               plotlyOutput("g5_anim", height = "480px"), height = "580px", q = "Q2",
               note = "Press Play. Each dot is a student; the y-axis is the share of enrolled units passed. Dropouts sink to 0% in semester 2.")
  ),

  # ---- Q3 --------------------------------------------------------------
  nav_panel(
    "Q3 Money",
    finding("Unpaid tuition fees is the strongest single signal in the data. Students in Portugal pay yearly tuition fees, unlike in Denmark, so money can decide whether a student stays."),
    graph_card("Graph 6. Dropout rate for students with and without financial problems",
               plotlyOutput("g6_money"), q = "Q3",
               note = "Orange = students in financial difficulty, grey = the comparison group. Correlation, not cause: fees may go unpaid because a student is already leaving.")
  ),

  # ---- Q4 --------------------------------------------------------------
  nav_panel(
    "Q4 Background",
    finding("Older students drop out far more often. Admission grade and parents' education matter much less."),
    layout_columns(
      col_widths = c(6, 6),
      graph_card("Graph 7. Age when enrolling, by final outcome", plotlyOutput("g7_age"), q = "Q4",
                 note = "Each curve shows how the students of one outcome are spread over ages. Dropouts have a long tail of older students."),
      graph_card("Graph 8. Admission grade by final outcome", plotlyOutput("g8_box"), q = "Q4",
                 note = "Admission grade = the national university entry score in Portugal, from 0 to 200. Box = middle 50% of students, line = median.")
    ),
    graph_card("Graph 9. Dropout rate by parents' education",
               plotlyOutput("g9_parents"), q = "Q4",
               note = "Students whose parent's education is unknown are left out (their dropout rate is 74%). Post-secondary / technical has only 16 mothers and 23 fathers, so its rate is uncertain.")
  ),

  # ---- Q5 --------------------------------------------------------------
  nav_panel(
    "Q5 Economy",
    finding("The economy at enrolment shows no clear link with dropout. There are only 10 distinct values, one per enrolment year."),
    graph_card("Graph 10. Dropout rate vs unemployment rate at enrolment",
               plotlyOutput("g10_econ"), q = "Q5",
               note = "Bubble size = number of students in that enrolment year and attendance group.")
  ),

  # ---- AI graph --------------------------------------------------------
  nav_panel(
    "AI graph",
    finding("Answers Q4: does the effect of age on dropout differ between women and men?"),
    layout_columns(
      col_widths = c(7, 5),
      graph_card("Graph 11 (AI-generated). Dropout rate by age group and gender",
                 plotlyOutput("g11_ai"), q = "Q4"),
      card(
        card_header("How this graph was made"),
        p(strong("Platform: "), "Claude (Anthropic), claude.ai."),
        p(strong("Prompt:")),
        tags$blockquote(class = "small",
          "I have a data frame students in R with columns age_group (17-20, 21-25, 26-35, 36+),",
          "gender (Female, Male) and outcome (Dropout, Enrolled, Graduate). Write ggplot2 code",
          "for a chart that shows the dropout rate per age group, with one line per gender,",
          "using colour-blind-safe colours, percent labels on the y-axis and a title that",
          "states the finding."),
        p(strong("Question answered: "), "Q4, background. ",
          "The AI's code was used as given, wrapped in ggplotly for tooltips.")
      )
    )
  ),

  # ---- D3 flow ---------------------------------------------------------
  nav_panel(
    "Student flow (D3)",
    finding("Follow every student from paying fees, through semester 1 and 2, to the final outcome."),
    card(
      full_screen = TRUE,
      card_header(span(class = "badge bg-secondary me-2", "Q2 + Q3"),
                  "Graph 12. Student flow: a custom D3.js visualization"),
      div(id = "flow-controls", class = "small mb-2",
          tags$label(tags$input(type = "checkbox", id = "flow-dots", checked = NA),
                     " Moving dots (one per student, sample)")),
      div(id = "student-flow", style = "width:100%; min-height:540px;"),
      card_footer(class = "small text-muted",
                  "Band width = number of students. Colour = final outcome. Hover a band or a box for numbers.",
                  "Drawn by hand in D3.js (www/student_flow.js); it follows the filters.")
    )
  ),

  # ---- Data ------------------------------------------------------------
  nav_panel(
    "Data",
    card(
      card_header("Filtered data",
                  downloadButton("dl_data", "Download CSV", class = "btn-sm float-end")),
      DTOutput("table")
    )
  ),

  # ---- Manual ----------------------------------------------------------
  nav_panel(
    "Manual",
    card(
      card_header("Report and user manual"),
      p("The project report doubles as the manual for this dashboard."),
      downloadButton("dl_report", "Download report (PDF)", class = "btn-primary"),
      hr(),
      h5("How to use the dashboard"),
      tags$ul(
        tags$li("Pick a tab in the top bar. Each tab answers one question and opens with the finding."),
        tags$li("Use the filters on the left to look at one course, gender, attendance type or age group. Reset filters brings back everyone."),
        tags$li("Hover any graph for exact numbers. Drag to zoom; double-click to zoom out. The expand icon on a card shows it full screen."),
        tags$li("Graph 5: press Play to see students move from semester 1 to semester 2."),
        tags$li("Student flow: hover a band to see how many students take that path."),
        tags$li("Data tab: browse or download the filtered students as CSV.")
      ),
      p(class = "small text-muted",
        "Data: Realinho et al. (2021), Predict Students' Dropout and Academic Success,",
        a("UCI Machine Learning Repository",
          href = "https://archive.ics.uci.edu/dataset/697/predict+students+dropout+and+academic+success",
          target = "_blank"), ", CC BY 4.0.")
    )
  )
)

# ---------------------------------------------------------------------
# 3. Server
# ---------------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateSelectizeInput(session, "course", selected = character(0))
    updateCheckboxGroupInput(session, "gender", selected = c("Female", "Male"))
    updateCheckboxGroupInput(session, "attendance", selected = c("Daytime", "Evening"))
    updateCheckboxGroupInput(session, "age_group", selected = levels(students$age_group))
  })

  filtered <- reactive({
    d <- students |>
      filter(gender %in% input$gender,
             attendance %in% input$attendance,
             age_group %in% input$age_group)
    if (length(input$course) > 0) d <- filter(d, course %in% input$course)
    d
  })

  # Stop with a friendly message instead of an error when nothing is left
  data_ok <- reactive({
    d <- filtered()
    validate(need(nrow(d) >= 10, "Fewer than 10 students match the filters. Widen the filters to see this graph."))
    d
  })

  output$n_selected <- renderText(
    paste0(comma(nrow(filtered())), " of ", comma(nrow(students)), " students selected")
  )

  # ---- KPIs ----
  share <- function(level) {
    d <- filtered()
    if (nrow(d) == 0) return("-")
    pct(mean(d$outcome == level))
  }
  output$kpi_n        <- renderText(comma(nrow(filtered())))
  output$kpi_dropout  <- renderText(share("Dropout"))
  output$kpi_enrolled <- renderText(share("Enrolled"))
  output$kpi_graduate <- renderText(share("Graduate"))

  # ---- Graph 1: 100% stacked bar by course ----
  output$g1_course <- renderPlotly({
    d <- data_ok() |>
      count(course, outcome, .drop = TRUE) |>
      group_by(course) |>
      mutate(share = n / sum(n), total = sum(n),
             dropout = sum(n[outcome == "Dropout"]) / sum(n)) |>
      ungroup() |>
      mutate(course = droplevels(reorder(course, dropout)),
             text = paste0(course, "<br>", outcome, ": ", pct(share),
                           " (", n, " of ", total, " students)"))
    avg <- mean(data_ok()$outcome == "Dropout")

    if (identical(input$g1_view, "deviation")) {
      # Deviation chart: how far each course is above or below the average dropout rate
      dev <- d |> distinct(course, dropout, total) |>
        mutate(diff = dropout - avg,
               side = if_else(diff >= 0, "Above average", "Below average"),
               text = paste0(course, "<br>Dropout: ", pct(dropout), " (average ", pct(avg), ")<br>",
                             if_else(diff >= 0, "+", ""), round(diff * 100), " percentage points",
                             "<br>", total, " students"))
      p <- ggplot(dev, aes(x = diff, y = course, fill = side, text = text)) +
        geom_col(width = 0.7) +
        geom_vline(xintercept = 0, colour = "grey30") +
        scale_fill_manual(values = c(`Above average` = "#D55E00", `Below average` = "#0072B2")) +
        scale_x_continuous(labels = function(x) paste0(if_else(x > 0, "+", ""), round(x * 100), " pts")) +
        labs(x = paste0("Dropout rate minus the average (", pct(avg), "), percentage points"),
             y = NULL, fill = NULL)
      return(as_plotly(p))
    }

    p <- ggplot(d, aes(x = share, y = course, fill = forcats::fct_rev(outcome), text = text)) +
      geom_col(width = 0.75, colour = "white", linewidth = 0.3) +
      geom_vline(xintercept = avg, colour = "grey15", linetype = "dashed") +
      scale_x_continuous(labels = percent, expand = c(0, 0)) +
      scale_fill_manual(values = outcome_cols, breaks = names(outcome_cols)) +
      labs(x = "Share of students", y = NULL, fill = NULL)
    as_plotly(p) |>
      layout(legend = list(traceorder = "reversed", y = 1.1),
             annotations = list(list(x = avg, y = 1.0, xref = "x", yref = "paper",
                                     text = paste0("Average dropout ", pct(avg)),
                                     showarrow = FALSE, xanchor = "left", yanchor = "bottom",
                                     font = list(size = 12))))
  })

  # ---- Graph 2: heatmap course x age group ----
  output$g2_heatmap <- renderPlotly({
    d <- data_ok() |>
      group_by(course, age_group) |>
      summarise(n = n(), rate = mean(outcome == "Dropout"), .groups = "drop") |>
      mutate(rate_shown = if_else(n >= 10, rate, NA_real_),
             text = paste0(course, "<br>Age ", age_group, "<br>",
                           if_else(n >= 10, paste0("Dropout: ", pct(rate)), "Too few students"),
                           " (n = ", n, ")"))
    course_order <- d |> group_by(course) |>
      summarise(r = weighted.mean(rate, n)) |> arrange(r) |> pull(course)
    d$course <- factor(d$course, levels = course_order)
    p <- ggplot(d, aes(x = age_group, y = course, fill = rate_shown, text = text)) +
      geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = if_else(is.na(rate_shown), "", pct(rate_shown))),
                size = 3, colour = if_else(!is.na(d$rate_shown) & d$rate_shown > 0.5, "white", "grey15")) +
      scale_fill_gradient(low = "#FDEBDD", high = "#9A3A00", labels = percent,
                          limits = c(0, 1), na.value = "grey95") +
      labs(x = "Age when enrolling (years)", y = NULL, fill = "Dropout rate")
    as_plotly(p) |> layout(legend = list(orientation = "v"))
  })

  # ---- Graph 3: scatter sem1 vs sem2 grade ----
  output$g3_scatter <- renderPlotly({
    d <- data_ok() |> filter(!is.na(sem1_grade), !is.na(sem2_grade))
    p <- ggplot(d, aes(x = sem1_grade, y = sem2_grade, colour = outcome,
                       text = paste0(course, "<br>Outcome: ", outcome,
                                     "<br>Sem 1: ", round(sem1_grade, 1),
                                     ", Sem 2: ", round(sem2_grade, 1)))) +
      geom_abline(slope = 1, intercept = 0, colour = "grey70", linetype = "dashed") +
      geom_point(alpha = if (isTRUE(input$g3_split)) 0.35 else 0.25, size = 1.3) +
      geom_smooth(aes(group = outcome), method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
      scale_colour_manual(values = outcome_cols) +
      coord_cartesian(xlim = c(9.5, 18.5), ylim = c(9.5, 18.5)) +
      labs(x = "Semester 1 average grade (0-20)", y = "Semester 2 average grade (0-20)", colour = NULL)
    if (isTRUE(input$g3_split)) p <- p + facet_wrap(~outcome, nrow = 1) + theme(legend.position = "none")
    as_plotly(p, legend = !isTRUE(input$g3_split))
  })

  # ---- Graph 4: dropout by units passed in semester 1 ----
  output$g4_units <- renderPlotly({
    d <- data_ok() |>
      mutate(units = pmin(sem1_approved, 10)) |>
      group_by(units) |>
      summarise(n = n(), rate = mean(outcome == "Dropout"), .groups = "drop") |>
      mutate(text = paste0(if_else(units == 10, "10+", as.character(units)),
                           " units passed<br>Dropout: ", pct(rate), " (n = ", n, ")"))
    p <- ggplot(d, aes(x = units, y = rate, text = text)) +
      geom_line(aes(group = 1), colour = "#D55E00", linewidth = 0.8) +
      geom_point(aes(size = n), colour = "#D55E00") +
      scale_size_area(max_size = 9, guide = "none") +
      scale_x_continuous(breaks = 0:10, labels = c(0:9, "10+")) +
      scale_y_continuous(labels = percent, limits = c(0, 1)) +
      labs(x = "Units passed in semester 1", y = "Dropout rate")
    zero <- d |> filter(units == 0)
    out <- as_plotly(p, legend = FALSE)
    if (nrow(zero) == 1) {
      out <- out |> layout(annotations = list(list(
        x = 0, y = zero$rate, xref = "x", yref = "y", ax = 10, ay = 150,
        text = paste0(pct(zero$rate), " of students who pass<br>no unit drop out"),
        showarrow = TRUE, arrowhead = 0, xanchor = "left", font = list(size = 12))))
    }
    out
  })

  # ---- Graph 5: animated, semester 1 -> semester 2 ----
  output$g5_anim <- renderPlotly({
    d <- data_ok() |>
      filter(sem1_enrolled > 0, sem2_enrolled > 0)
    if (nrow(d) > 1500) { set.seed(42); d <- slice_sample(d, n = 1500) }
    set.seed(1)
    d$jitter <- runif(nrow(d), -0.025, 0.025)
    long <- d |>
      transmute(id, admission_grade, outcome, course, jitter,
                `Semester 1` = sem1_pass_rate, `Semester 2` = sem2_pass_rate) |>
      pivot_longer(c(`Semester 1`, `Semester 2`), names_to = "semester", values_to = "pass") |>
      mutate(y = pmin(pmax(pass + jitter, -0.03), 1.03),
             text = paste0(course, "<br>Outcome: ", outcome,
                           "<br>Units passed: ", pct(pass)))
    plot_ly() |>
      add_markers(data = long, x = ~admission_grade, y = ~y, color = ~outcome,
                  colors = outcome_cols, frame = ~semester, ids = ~id,
                  text = ~text, hoverinfo = "text",
                  marker = list(size = 6, opacity = 0.55)) |>
      layout(xaxis = list(title = "Admission grade (entry score, 0-200)"),
             yaxis = list(title = "Share of enrolled units passed", tickformat = ".0%",
                          range = c(-0.08, 1.08)),
             legend = list(orientation = "h", x = 0, y = 1.08)) |>
      animation_opts(frame = 1500, transition = 1200, easing = "cubic-in-out", redraw = FALSE) |>
      animation_slider(currentvalue = list(prefix = "")) |>
      config(displaylogo = FALSE)
  })

  # ---- Graph 6: financial factors ----
  output$g6_money <- renderPlotly({
    s <- data_ok()
    one <- function(flag, factor_name, risk_label, other_label) {
      s |>
        mutate(group = if_else(flag, "Financial risk group", "Comparison group")) |>
        group_by(group) |>
        summarise(rate = mean(outcome == "Dropout"), n = n(), .groups = "drop") |>
        mutate(factor = factor_name,
               label = if_else(group == "Financial risk group", risk_label, other_label))
    }
    fin <- bind_rows(
      one(s$debtor == "Yes", "Debt", "Debtor", "Not debtor"),
      one(s$fees_up_to_date == "No", "Tuition fees", "Not paid", "Paid"),
      one(s$scholarship == "No", "Scholarship", "No scholarship", "Scholarship")
    ) |>
      mutate(group = factor(group, levels = c("Comparison group", "Financial risk group")),
             text = paste0(label, ": ", pct(rate), " dropout (n = ", comma(n), ")"))
    p <- ggplot(fin, aes(x = factor, y = rate, fill = group, text = text)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.7) +
      geom_text(aes(label = paste0(label, "\n", pct(rate)), y = rate + 0.07),
                position = position_dodge(width = 0.8), size = 3.3) +
      scale_y_continuous(labels = percent, limits = c(0, 1.1), expand = c(0, 0)) +
      scale_fill_manual(values = risk_cols) +
      labs(x = NULL, y = "Dropout rate", fill = NULL)
    as_plotly(p)
  })

  # ---- Graph 7: age density ----
  output$g7_age <- renderPlotly({
    p <- ggplot(data_ok(), aes(x = age, fill = outcome, colour = outcome)) +
      geom_density(alpha = 0.35, adjust = 1.2) +
      scale_fill_manual(values = outcome_cols) +
      scale_colour_manual(values = outcome_cols, guide = "none") +
      scale_x_continuous(limits = c(17, 60)) +
      labs(x = "Age when enrolling (years)", y = "Share of students (density)", fill = NULL)
    as_plotly(p, tooltip = c("x", "fill"))
  })

  # ---- Graph 8: admission grade boxplot ----
  output$g8_box <- renderPlotly({
    p <- ggplot(data_ok(), aes(x = outcome, y = admission_grade, fill = outcome)) +
      geom_boxplot(width = 0.6, outlier.alpha = 0.3) +
      scale_fill_manual(values = outcome_cols) +
      labs(x = "Final outcome", y = "Admission grade (entry score, 0-200)")
    as_plotly(p, tooltip = "y", legend = FALSE)
  })

  # ---- Graph 9: parents' education dot plot ----
  output$g9_parents <- renderPlotly({
    d <- data_ok() |>
      select(outcome, Mother = mother_edu, Father = father_edu) |>
      pivot_longer(c(Mother, Father), names_to = "parent", values_to = "edu") |>
      filter(!is.na(edu)) |>
      group_by(parent, edu) |>
      summarise(n = n(), rate = mean(outcome == "Dropout"), .groups = "drop") |>
      mutate(text = paste0(parent, ": ", edu, "<br>Dropout: ", pct(rate), " (n = ", n, ")"))
    p <- ggplot(d, aes(x = rate, y = edu)) +
      geom_line(aes(group = edu), colour = "grey75", linewidth = 1.2) +
      geom_point(aes(colour = parent, text = text), size = 3.5) +
      scale_colour_manual(values = c(Mother = "#CC79A7", Father = "#009E73")) +
      scale_x_continuous(labels = percent, limits = c(0, NA)) +
      labs(x = "Dropout rate", y = "Parent's highest education", colour = NULL)
    as_plotly(p)
  })

  # ---- Graph 10: economy bubble ----
  output$g10_econ <- renderPlotly({
    d <- data_ok() |>
      group_by(unemployment_rate, gdp, attendance) |>
      summarise(rate = mean(outcome == "Dropout"), n = n(), .groups = "drop") |>
      mutate(text = paste0("Unemployment ", unemployment_rate, "%, GDP growth ", gdp,
                           "%<br>", attendance, ": ", pct(rate), " dropout (n = ", n, ")"))
    p <- ggplot(d, aes(x = unemployment_rate, y = rate, size = n, colour = attendance, text = text)) +
      geom_point(alpha = 0.75) +
      scale_size_area(max_size = 14, guide = "none") +
      scale_colour_manual(values = c(Daytime = "#0072B2", Evening = "#D55E00")) +
      scale_y_continuous(labels = percent, limits = c(0, 1)) +
      labs(x = "Unemployment rate in Portugal in the year of enrolment (%)", y = "Dropout rate", colour = NULL)
    as_plotly(p)
  })

  # ---- Graph 11: AI-generated (Claude, prompt in the UI) ----
  output$g11_ai <- renderPlotly({
    ai_data <- data_ok() |>
      group_by(age_group, gender) |>
      summarise(dropout_rate = mean(outcome == "Dropout"), n = n(), .groups = "drop")
    p <- ggplot(ai_data, aes(x = age_group, y = dropout_rate, colour = gender, group = gender,
                             text = paste0(gender, ", ", age_group, ": ", pct(dropout_rate),
                                           " (n = ", n, ")"))) +
      geom_line(linewidth = 1) +
      geom_point(size = 3) +
      scale_colour_manual(values = c(Female = "#CC79A7", Male = "#009E73")) +
      scale_y_continuous(labels = percent, limits = c(0, 1)) +
      labs(title = "Dropout rises with age for both women and men",
           x = "Age at enrolment", y = "Dropout rate", colour = NULL)
    as_plotly(p) |> layout(legend = list(orientation = "h", x = 0, y = -0.2),
                           margin = list(t = 60))
  })

  # ---- Graph 12: D3 flow, data sent to www/student_flow.js ----
  observe({
    d <- filtered() |> select(f = fees_stage, s1 = sem1_stage, s2 = sem2_stage, o = outcome)
    d$o <- as.character(d$o)
    session$sendCustomMessage("flow_data", list(rows = d))
  })

  # ---- Data table and downloads ----
  output$table <- renderDT({
    datatable(filtered() |> select(course:outcome), rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE))
  })

  output$dl_data <- downloadHandler(
    filename = function() "students_filtered.csv",
    content = function(file) write_csv(filtered() |> select(course:outcome), file)
  )

  output$dl_report <- downloadHandler(
    filename = function() if (file.exists("www/report.pdf")) "DV_E26_group16_report.pdf" else "DV_E26_user_manual.md",
    content = function(file) {
      if (file.exists("www/report.pdf")) file.copy("www/report.pdf", file)
      else file.copy("report/user_manual.md", file)
    }
  )
}

shinyApp(ui, server)
