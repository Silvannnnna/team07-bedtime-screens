# Bedtime screens and sleep: Shiny dashboard
# Copy for publishing: the aggregate tables are in data/
# The app only reads aggregate tables (no student identifiers).

library(shiny)
library(bslib)
library(tidyverse)

# Chart functions and the shared colour palette
source("charts.R", local = TRUE)

dash_theme <- theme(
  text = element_text(colour = "#1B2412"),
  plot.title = element_text(face = "bold", size = 15),
  plot.subtitle = element_text(colour = "#6B7560"),
  panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(),
  plot.background = element_rect(fill = NA, colour = NA)
)

read_result <- function(name) {
  path <- file.path("data", paste0(name, ".csv"))
  if (!file.exists(path)) stop("Missing ", path, ". Copy the table from 04_data/ into data/.")
  read_csv(path, show_col_types = FALSE)
}

audit <- read_result("audit")
group_summary <- read_result("group_summary")
paired <- read_result("paired_comparison")
difference_bins <- read_result("difference_bins")
models <- read_result("models")
context <- read_result("context_kisdi")

n_nights <- audit$value[audit$step == "Nights analysed"]
n_students <- audit$value[audit$step == "Students analysed"]
pct_late <- audit$value[audit$step == "Share of analysed nights logged 3+ days late (%)"]
has_kisdi <- nrow(context) > 1

# Every sentence below takes its numbers from the result tables.
main_model <- filter(models, model == "1. Main (student fixed effects)", comparison == "Short-form vs no screen")
type_model <- filter(models, model == "1. Main (student fixed effects)", comparison == "Short-form vs other screen")
other_model <- filter(models, model == "1. Main (student fixed effects)", comparison == "Other screen vs no screen")
adjusted <- filter(models, model == "3. + weekend + day type", comparison == "Short-form vs no screen")
no_late <- filter(models, model == "5. Without logs 3+ days late", comparison == "Short-form vs no screen")
other_no_late <- filter(models, model == "5. Without logs 3+ days late", comparison == "Other screen vs no screen")
same_day <- filter(models, startsWith(model, "7."), comparison == "Short-form vs no screen")
same_day_type <- filter(models, startsWith(model, "7."), comparison == "Short-form vs other screen")
other_no_extreme <- filter(models, startsWith(model, "8."), comparison == "Other screen vs no screen")
minutes_ci <- function(est, low, high) sprintf("%+.0f min (95%% interval %+.0f to %+.0f)", est, low, high)

caution <- function(text) div(class = "caution", tags$b("Read with care: "), text)

# KPI card: big number, pill, and a small interval bar around zero (scale -60 to +60 min)
kpi <- function(label, row, note) {
  lim <- 60
  pos <- function(x) pmin(100, pmax(0, (x + lim) / (2 * lim) * 100))
  div(class = "kpi",
      div(class = "kpi-label", label),
      div(class = "kpi-value", sprintf("%+.0f", row$minutes), span(class = "kpi-unit", "min"),
          span(class = "pill", if (row$ci_low <= 0 && row$ci_high >= 0) "interval includes 0" else "interval excludes 0")),
      div(class = "kpi-note", note),
      div(class = "range",
          div(class = "range-ci", style = sprintf("left:%.1f%%;width:%.1f%%", pos(row$ci_low), pos(row$ci_high) - pos(row$ci_low))),
          div(class = "range-zero"),
          div(class = "range-est", style = sprintf("left:%.1f%%", pos(row$minutes)))),
      div(class = "range-scale", span("-60"), span("0"), span("+60 min")))
}

css <- "
body { background:#EEF0EA; font-family:'Inter','Helvetica Neue',Arial,sans-serif; color:#1B2412; }
.container-fluid { max-width:1180px; padding:18px 18px 40px; }
.hero { position:relative; border-radius:22px; padding:26px 32px 0; color:#fff; overflow:hidden;
  background:
    repeating-linear-gradient(90deg, rgba(0,0,0,.20) 0 3px, rgba(255,255,255,.00) 3px 10px),
    radial-gradient(ellipse at 62% 38%, rgba(214,220,90,.85), rgba(214,220,90,0) 55%),
    linear-gradient(110deg, #1D3010 0%, #3C5314 45%, #6F7F1B 100%); }
.hero { text-align:left; padding-bottom:26px; }
.hero small { opacity:.85; }
.hero h1 { font-size:3rem; font-weight:500; margin:10px 0 4px; line-height:1.15; }
.hero h1 em { font-weight:700; }
.hero .sub { max-width:680px; opacity:.92; margin:0 0 14px; }
.chips span { display:inline-block; background:rgba(0,0,0,.55); border-radius:999px; padding:4px 12px; font-size:.78rem; margin-right:8px; }
.hero-nav { margin-top:22px; }
.main-panel { background:#F4F5F1; border-radius:0 0 22px 22px; padding:22px 22px 26px; }
.nav-underline { --bs-nav-underline-link-active-color:#fff; border:0; gap:6px; }
.nav-underline .nav-link { color:#5B6650; font-size:.9rem; padding:10px 18px; border-radius:999px; border:0; margin:10px 0 6px; }
.nav-underline .nav-link:hover { background:#E3E7D8; }
.nav-underline .nav-link.active { background:#1B2412; color:#fff; font-weight:600; border:0; }
.tab-content { background:#F4F5F1; }
.dcard { background:#fff; border-radius:20px; padding:20px 22px; box-shadow:0 1px 2px rgba(20,30,10,.04); height:100%; }
.dcard h3 { font-size:1.05rem; font-weight:600; margin:0 0 4px; }
.dcard .lead-s { color:#6B7560; font-size:.85rem; margin-bottom:10px; }
.kpi { background:#fff; border-radius:20px; padding:18px 22px; height:100%; }
.kpi-label { font-size:.8rem; color:#6B7560; margin-bottom:8px; }
.kpi-value { font-size:2.5rem; font-weight:600; letter-spacing:-.02em; line-height:1.1; }
.kpi-unit { font-size:1rem; font-weight:500; color:#6B7560; margin-left:4px; }
.pill { font-size:.7rem; font-weight:500; background:#ECEFE4; color:#4C5A2A; border-radius:999px; padding:3px 9px; margin-left:12px; vertical-align:middle; letter-spacing:0; }
.kpi-note { font-size:.8rem; color:#6B7560; margin:6px 0 14px; min-height:2.4em; }
.range { position:relative; height:10px; background:#ECEFE4; border-radius:999px; }
.range-ci { position:absolute; top:0; bottom:0; background:#B5C96A; border-radius:999px; }
.range-zero { position:absolute; left:50%; top:-4px; bottom:-4px; width:2px; background:#1B2412; }
.range-est { position:absolute; top:-3px; width:16px; height:16px; margin-left:-8px; border-radius:50%; background:#3F2B8F; border:3px solid #fff; box-shadow:0 1px 3px rgba(0,0,0,.25); }
.range-scale { display:flex; justify-content:space-between; font-size:.68rem; color:#9AA38C; margin-top:6px; }
.caution { background:#F7F3E3; border-radius:12px; padding:10px 14px; font-size:.82rem; color:#5B5530; margin-top:12px; }
.meaning p { margin-bottom:.7rem; font-size:.92rem; }
.dcard ul { padding-left:1.1rem; font-size:.9rem; } .dcard li { margin-bottom:.4rem; }
.form-select { border-radius:999px; max-width:340px; }
.alert-warning { border-radius:14px; }
.shiny-text-output { font-size:.88rem; color:#4C5A2A; margin-top:6px; }
"

ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#7E9B2F"),
  title = "Bedtime screens and sleep",
  tags$head(tags$style(HTML(css))),

  div(class = "hero",
      tags$small("ML4HS final project · Team 07"),
      h1("Do screens before bed go with shorter sleep,", tags$br(), tags$em("and does the type of media matter?")),
      p(class = "sub",
        "This dashboard helps university students understand how screens at bedtime relate to ",
        "their sleep duration, so that they can decide which habits are worth testing."),
      div(class = "chips",
          span(format(n_nights, big.mark = ","), " nights"),
          span(n_students, " students")),
      div(class = "hero-nav", id = "heronav")),

  navset_underline(
    id = "tabs",
    nav_panel("Overview",
      div(class = "main-panel",
        layout_columns(
          col_widths = c(4, 4, 4), fill = FALSE,
          kpi("Short-form vs other screens", type_model,
              "Same student, main model. No clear difference in sleep."),
          kpi("Short-form vs no screen", main_model,
              "Same student, main model. Small gap, interval includes 0."),
          kpi("Other screens vs no screen", other_model,
              sprintf("Slightly more sleep, but %+.0f min without late logs and %+.0f without extreme nights. See tab 3.", other_no_late$minutes, other_no_extreme$minutes))
        ),
        br(),
        layout_columns(
          col_widths = c(7, 5), fill = FALSE,
          div(class = "dcard",
              h3("1. Class evidence: no sign of shorter sleep on screen nights"),
              div(class = "lead-s", "Average sleep by what the student did before bed."),
              plotOutput("groups_plot", height = 340),
              caution("These bars compare group averages and not all students appear in every group. Tab 2 compares each student with themselves.")),
          div(class = "dcard meaning",
              h3("What this means"),
              p(tags$b("Observation: "), sprintf(
                "When we compared nights within the same student, we found no clear evidence that students slept less after watching short-form videos than after using other screens: %s. Compared with no screen: %s.",
                minutes_ci(type_model$minutes, type_model$ci_low, type_model$ci_high),
                minutes_ci(main_model$minutes, main_model$ci_low, main_model$ci_high))),
              p(tags$b("Possible explanation: "),
                "On relaxed evenings, with no early class next day, students may both scroll in bed and sleep longer. We did not test this."),
              p(tags$b("What we cannot conclude: "),
                "That screens help sleep, or that they are harmless. We measure hours only, not sleep quality or bedtime."),
              p(tags$b("Next question: "),
                "Do screens move bedtime later? We would need bedtime and wake-up time, logged the same morning."))
        )
      )),

    nav_panel("Same student",
      div(class = "main-panel",
        div(class = "dcard",
            h3("2. Same student, different nights"),
            div(class = "lead-s", "Each bar counts students. Left of the dashed line: less sleep on screen nights."),
            selectInput("comparison", NULL, choices = unique(models$comparison),
                        selected = "Short-form vs no screen"),
            plotOutput("within_plot", height = 320),
            textOutput("within_text"),
            caution("An average difference does not describe every student. Some students sleep less on screen nights.")))),

    nav_panel("How solid is it?",
      div(class = "main-panel",
        div(class = "dcard",
            h3("3. Does the result survive other analysis choices?"),
            div(class = "lead-s", "Each row is one analysis choice. Intervals that cross the dashed line mean no clear difference."),
            plotOutput("models_plot", height = 620),
            caution(paste0("Short-form vs no screen: with day type controlled ",
                           minutes_ci(adjusted$minutes, adjusted$ci_low, adjusted$ci_high),
                           "; without late entries ",
                           minutes_ci(no_late$minutes, no_late$ci_low, no_late$ci_high),
                           ". The date pairing matters: with the same-day sleep entry it is ",
                           minutes_ci(same_day$minutes, same_day$ci_low, same_day$ci_high),
                           " (short-form vs other screens: ",
                           minutes_ci(same_day_type$minutes, same_day_type$ci_low, same_day_type$ci_high), "). Without nights under 3 h or over 14 h, other screens vs no screen is ",
                           minutes_ci(other_no_extreme$minutes, other_no_extreme$ci_low, other_no_extreme$ci_high), ".")))) ),

    nav_panel("KISDI context",
      div(class = "main-panel",
        div(class = "dcard",
            h3("4. Context: Korea Media Panel (KISDI), not merged with class data"),
            div(class = "lead-s", "KISDI widens the context. It does not test our claim."),
            if (has_kisdi) {
              tagList(
                plotOutput("kisdi_plot", height = 340),
                caution("Different people, dates and measures. Class: any screen ticked at bedtime. KISDI: smartphone or home TV as main medium in the last awake hour (15-minute time diary, unweighted)."))
            } else {
              div(class = "alert alert-warning",
                  "KISDI summary not found. Put d25v32_KMP_csv.csv in the data folder and run 03_code/analysis.R again.")
            }))),

    nav_panel("Limits & method",
      div(class = "main-panel",
        layout_columns(
          col_widths = c(6, 6), fill = FALSE,
          div(class = "dcard",
              h3("Limits"),
              tags$ul(
                tags$li("Small sample: one class, not representative of all students."),
                tags$li("Self-reported sleep and screen use, mostly rounded to whole or half hours."),
                tags$li("No causality: this is an association."),
                tags$li("An unticked box may be a form default rather than a real \"no\"."),
                tags$li(sprintf("Sleep relies on recall: %.0f%% of nights rely on at least one log sent 3 or more days late.", pct_late)),
                tags$li("Reverse direction is possible: a short or bad night can change screen habits, and free time can drive both."),
                tags$li("Assumption: logs were filled before bed, so one day's screens go with the next day's sleep entry. Not every student may have done so."))),
          div(class = "dcard",
              h3("Method note"),
              tags$ul(
                tags$li("Source: class daily self-logs, frozen on 2026-11-22. One row = one night: screens from the log of day D, sleep hours from the log of D+1 (latest submission per student and day)."),
                tags$li("Groups: no screen; screen without short-form; short-form. Music and reading are not counted as screens. Logs with no media answer at all are excluded."),
                tags$li("Tab 1 chart: mean of each student's own means. Tab 2: paired difference within student."),
                tags$li("Tab 3: models 1-5 are linear models with student fixed effects and standard errors clustered by student; model 6 is a mixed model with a random student intercept; model 7 pairs screens with the same log's sleep hours, for comparison; model 8 repeats model 1 without nights under 3 h or over 14 h."),
                tags$li("Privacy: aggregates only; histograms use wide ranges with at least 5 students each. No student identifiers."),
                tags$li("AI use: code drafted with Claude; see the AI use log."))))))
  )
)

server <- function(input, output, session) {
  output$groups_plot <- renderPlot(plot_groups(group_summary) + dash_theme, res = 96, bg = "transparent")
  output$within_plot <- renderPlot(plot_within(difference_bins, input$comparison) + dash_theme, res = 96, bg = "transparent")
  output$within_text <- renderText({
    r <- filter(paired, comparison == input$comparison)
    sprintf("%s: %s, median %+.0f min. %.0f%% of the %d students slept less in the first condition. Effect size dz = %.2f.",
            r$comparison, minutes_ci(r$mean_minutes, r$ci_low, r$ci_high), r$median_minutes,
            r$pct_students_less_sleep, r$students, r$cohen_dz)
  })
  output$models_plot <- renderPlot(plot_models(models) + dash_theme, res = 96, bg = "transparent")
  output$kisdi_plot <- renderPlot(plot_context(context) + dash_theme, res = 96, bg = "transparent")
}

shinyApp(ui, server)
