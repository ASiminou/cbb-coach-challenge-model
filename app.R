# app.R — Coach's challenge calculator (out-of-bounds calls)
# Run 01-05 first (they create output/calculator_wp_table.csv and
# output/calculator_params.json), then in the Console:  shiny::runApp()
#
# Built for a video coordinator: tap in the game state, read one number.

library(shiny)
library(tidyverse)

out_dir <- "output"
wp_tab  <- read_csv(file.path(out_dir, "calculator_wp_table.csv"), show_col_types = FALSE)
params  <- jsonlite::read_json(file.path(out_dir, "calculator_params.json"), simplifyVector = TRUE)

margins <- sort(unique(wp_tab$margin))
times   <- sort(unique(wp_tab$time_left))

# One WP matrix (rows = margin, cols = time) per team-strength / home combo
wp_mats <- wp_tab |>
  group_by(strength_diff, home) |>
  group_map(\(d, key) {
    m <- d |> arrange(margin, time_left) |>
      pivot_wider(names_from = time_left, values_from = wp) |>
      column_to_rownames("margin") |> as.matrix()
    list(key = paste(key$strength_diff, key$home), mat = m[, as.character(times)])
  })
names(wp_mats) <- map_chr(wp_mats, "key")
wp_mats <- map(wp_mats, "mat")

# Win probability for the team WITH the ball (bilinear interpolation)
wp_ball <- function(m, t, sd, h) {
  M <- wp_mats[[paste(sd, h)]]
  m <- pmin(pmax(m, min(margins)), max(margins))
  t <- pmin(pmax(t, min(times)), max(times))
  i <- findInterval(m, margins, all.inside = TRUE)
  j <- findInterval(t, times, all.inside = TRUE)
  fm <- (m - margins[i]) / (margins[i + 1] - margins[i])
  ft <- (t - times[j]) / (times[j + 1] - times[j])
  M[cbind(i, j)] * (1 - fm) * (1 - ft) + M[cbind(i + 1, j)] * fm * (1 - ft) +
    M[cbind(i, j + 1)] * (1 - fm) * ft + M[cbind(i + 1, j + 1)] * fm * ft
}

shot_adj <- function(s) approx(params$epp$shot_clock, params$epp$vs_full,
                               xout = pmin(pmax(s, 0), 30), rule = 2)$y

# Same rule as 05_threshold.R
confidence_needed <- function(m, t, s, sd, h, challenge_number, timeout_value) {
  s <- pmin(s, t)
  G <- wp_ball(m + shot_adj(s), t, sd, h) - (1 - wp_ball(-m, t, -sd, -h))
  G <- pmax(G, 0)
  T <- timeout_value
  O <- pmin(params$lambda_sec * t, 1) * params$avg_value
  p <- if (challenge_number == 1) (T + O) / (G + T + O) else (T + O) / pmax(G + T, 1e-9)
  list(p_star = pmin(p, 1), gain = G, cost = T + O)
}

strength_choices <- c("Underdog by 10" = -10, "Underdog by 5" = -5, "Even" = 0,
                      "Favored by 5" = 5, "Favored by 10" = 10)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { font-size: 16px; }
    .big { font-size: 64px; font-weight: 700; line-height: 1; margin: 6px 0; }
    .verdict { font-size: 20px; font-weight: 600; }
    .go { color: #1f6fd1; } .hold { color: #e4002b; }
    .sub { color: #555; font-size: 14px; }
    .irs--shiny .irs-bar { background: #1f6fd1; border-color: #1f6fd1; }
  "))),
  titlePanel("Out-of-bounds challenge calculator"),
  sidebarLayout(
    sidebarPanel(width = 4,
      sliderInput("margin", "Score margin (our team)", min = -20, max = 20, value = 0, step = 1),
      sliderInput("min_left", "Minutes left in the game", min = 0, max = 40, value = 5, step = 0.5),
      sliderInput("shot", "Shot clock if we get the ball", min = 0, max = 30, value = 30, step = 1),
      radioButtons("chal", "Which challenge?", c("1st" = 1, "2nd (last)" = 2), inline = TRUE),
      radioButtons("home", "Where", c("Home" = 1, "Neutral" = 0, "Away" = -1), selected = 0, inline = TRUE),
      selectInput("sd", "Team strength", strength_choices, selected = 0),
      radioButtons("to", "Timeout value",
                   c("Aggressive (1%)" = "aggressive", "Moderate (2%)" = "moderate",
                     "Conservative (3%)" = "conservative"), selected = "moderate")
    ),
    mainPanel(width = 8,
      uiOutput("answer"),
      plotOutput("grid", height = "380px")
    )
  )
)

server <- function(input, output, session) {
  res <- reactive({
    confidence_needed(input$margin, max(input$min_left * 60, 1), input$shot,
                      as.numeric(input$sd), as.numeric(input$home),
                      as.numeric(input$chal), params$timeout_levels[[input$to]])
  })

  output$answer <- renderUI({
    r <- res(); pct <- round(100 * r$p_star)
    tagList(
      div(class = "sub", "Challenge if you are at least"),
      div(class = "big", if (pct >= 100) "Don't" else paste0(pct, "%")),
      div(class = "sub", if (pct >= 100) "a challenge can't pay off here" else "sure the call is wrong"),
      div(class = "sub", sprintf("Win probability gained if overturned: %.1f%%  |  Cost if it fails: %.1f%%",
                                 100 * r$gain, 100 * r$cost)),
      br()
    )
  })

  output$grid <- renderPlot({
    sd <- as.numeric(input$sd); h <- as.numeric(input$home)
    g <- crossing(t = seq(2385, 15, by = -30), m = -20:20)
    g$p_star <- confidence_needed(g$m, g$t, input$shot, sd, h, as.numeric(input$chal),
                                  params$timeout_levels[[input$to]])$p_star
    ggplot(g, aes(t / 60, m)) +
      geom_tile(aes(fill = p_star)) +
      annotate("point", x = input$min_left, y = input$margin, size = 6, shape = 21,
               fill = "white", colour = "black", stroke = 1.5) +
      scale_x_reverse(breaks = c(40, 30, 20, 10, 0)) +
      scale_fill_gradient2(low = "#1f6fd1", mid = "grey92", high = "#e4002b", midpoint = 0.5,
                           limits = c(0, 1), labels = scales::percent) +
      labs(x = "Minutes left", y = "Score margin (our team)", fill = "Confidence\nneeded",
           subtitle = "White dot = current game state") +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)
