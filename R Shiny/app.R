#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# R Shiny / app.R
#
# Dashboard + natural-language "Ask the Analysis" feature (RAG).
#
# Before the first run (from this folder):
#   source("00_prepare_app_data.R")     # analysis -> data/app_data.rds
#   source("01_build_knowledge_base.R") # results  -> knowledge_base/*.md
#   source("02_evaluate_rag.R")         # optional: scores the RAG feature (not shown in the app)
#
# For LLM answers, start Ollama in a terminal first:  ollama serve
# (model: llama3.1:8b). Without it, the app still runs and the
# Ask page returns the retrieved passages (retrieval-only mode).
#
# Run:  shiny::runApp()
#####################################################################

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(reactable)
library(commonmark)

source("R/rag.R")
source("R/suggested_questions.R")

## ---- Load precomputed results ----------------------------------------------------
app  <- readRDS("data/app_data.rds")
rag  <- load_or_build_rag("knowledge_base", "data/rag_index.rds")
backend_label <- function(b) switch(b %||% "tfidf",
  hybrid = "hybrid search (50% TF-IDF + 50% all-MiniLM-L6-v2)",
  ollama = "all-MiniLM-L6-v2 via Ollama", "TF-IDF (built in R)")

ex   <- app$explore_sample
mm   <- app$model$metrics
beta <- app$model$coefficients
dow_levels  <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
rate_levels <- c("Standard", "JFK", "Newark", "Nassau/Westchester", "Negotiated")
dist_levels <- levels(ex$distance_bin)
month_lab   <- setNames(sprintf("2012-%02d", 1:12), month.abb)

## ---- Palette + formatting helpers -------------------------------------------------
COL <- list(asphalt = "#23272E", medallion = "#F5B700", led = "#FF4D3A",
            ink = "#1D4E89", slate = "#6B7480", rule = "#D5D9DE", curb = "#ECEEF0")
pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
usd <- function(x) sprintf("$%.2f", x)
big <- function(x) format(round(x), big.mark = ",")

# One place for plotly styling so every chart matches.
style_plot <- function(p, ...) {
  base <- list(
    font = list(family = "Public Sans, system-ui, sans-serif", size = 12, color = "#1E2228"),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    margin = list(l = 10, r = 10, t = 10, b = 10),
    hoverlabel = list(font = list(family = "DM Mono, monospace")),
    xaxis = list(gridcolor = COL$rule, zeroline = FALSE),
    yaxis = list(gridcolor = COL$rule, zeroline = FALSE),
    legend = list(orientation = "h", y = -0.18)
  )
  # chart-specific settings are merged into (not appended after) the defaults
  args <- modifyList(base, list(...))
  do.call(layout, c(list(p), args)) |>
    config(displayModeBar = FALSE)
}

# Taxi-meter readout (the app's signature element). Digits use a
# seven-segment font; units sit in the label so the LED stays numeric.
meter_window <- function(label, value_id = NULL, value = NULL, big = FALSE) {
  div(class = paste("meter-window", if (big) "big"),
      div(class = "lbl", label),
      if (!is.null(value_id)) uiOutput(value_id, class = "led") else div(class = "led", value))
}

## ---- Typical 2012 fare for a given distance (used by the Tip Meter) -----------------
fare_fit <- lm(fare_amount ~ trip_distance, data = ex |> filter(rate_group == "Standard"))
flat_fare <- ex |> filter(!is.na(rate_group)) |> group_by(rate_group) |>
  summarise(med = median(fare_amount), .groups = "drop")
typical_fare <- function(dist, rate) {
  if (rate %in% c("JFK")) return(flat_fare$med[flat_fare$rate_group == rate])
  f <- unname(coef(fare_fit)[1] + coef(fare_fit)[2] * dist)
  if (rate %in% c("Newark", "Nassau/Westchester", "Negotiated")) f <- f * 1.15
  round(max(2.5, f) * 2) / 2
}

predict_tip <- function(dist, fare, weekend, rate, pax, tolls, extra) {
  x <- c(1, dist, fare, as.numeric(weekend),
         rate == "Nassau/Westchester", rate == "Negotiated", rate == "Newark", rate == "Standard",
         pax, tolls, extra)
  max(0, sum(beta * x))
}

## ---- Suggested questions: see R/suggested_questions.R ----------------------------------

#####################################################################
# UI
#####################################################################

theme <- bs_theme(
  version = 5, bg = "#ECEEF0", fg = "#1E2228", primary = COL$ink, secondary = COL$slate,
  base_font = font_collection("Public Sans", "system-ui", "sans-serif"),
  heading_font = font_collection("Barlow Condensed", "Arial Narrow", "sans-serif"),
  code_font = font_collection("DM Mono", "monospace"),
  "border-radius" = "6px"
)

head_tags <- tags$head(
  tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
  tags$link(rel = "stylesheet", href = paste0(
    "https://fonts.googleapis.com/css2?family=Barlow+Condensed:wght@500;600;700",
    "&family=DM+Mono:wght@400;500&family=Public+Sans:wght@400;600;700&display=swap")),
  tags$link(rel = "stylesheet", href = "styles.css"),
  # Ctrl/Cmd + Enter submits a question
  tags$script(HTML(
    "$(document).on('keydown', '#question', function(e){
       if ((e.metaKey || e.ctrlKey) && e.key === 'Enter') { $('#ask').click(); }
     });"))
)

## ---- Page 1: Overview ----------------------------------------------------------------
wk <- app$by_weekend
rt <- app$by_rate
db <- app$by_distance

overview_page <- nav_panel(
  "Overview",
  div(class = "container-xxl",
    div(class = "hero",
      div(
        div(class = "eyebrow", "NYC Yellow Taxi · 2012 · credit-card trips · 10 AM–2 PM pickups"),
        h1(HTML("New Yorkers <em>tip the meter</em>, not the ride")),
        p(class = "lede",
          sprintf("Across %s midday credit-card trips, riders tipped %s of the fare on average. ",
                  big(app$counts$n_clean), pct(app$overall$mean_tip_pct)),
          "That ~20% norm holds when a meter is running. It slips when the price is negotiated, ",
          "and it bends upward on short trips, where riders round to a flat dollar instead of doing the math."),
        p(class = "small-note",
          "Every number on this dashboard comes from the 2012 TLC parquet files, cleaned and modeled in R. ",
          "Use the tabs above to filter the insights, try the tip model, or ask a question in plain English.")
      ),
      div(class = "meter", style = "--cols: 2;",
        div(class = "meter-top", span("Midday average"), span(class = "flag", "HIRED")),
        div(class = "meter-windows",
          div(style = "grid-column: span 2;",
              meter_window("Avg tip · % of fare", value = sprintf("%.1f", 100 * app$overall$mean_tip_pct), big = TRUE)),
          meter_window("Avg tip · $", value = sprintf("%.2f", app$overall$mean_tip_amt)),
          meter_window("Avg fare · $", value = sprintf("%.2f", app$overall$mean_fare))
        ),
        div(class = "meter-foot", sprintf("%s TRIPS · %s ZERO-TIP · %s WHOLE-DOLLAR TIPS",
                                          big(app$counts$n_clean), pct(app$overall$share_zero_tip),
                                          pct(app$overall$share_round_tip)))
      )
    ),

    div(class = "finding",
      div(class = "tag", "Insight 1", tags$b(sprintf("+%.2f pts", 100 * (wk$mean_tip_pct[1] - wk$mean_tip_pct[2])))),
      div(h3("Weekday riders tip a little more than weekend riders"),
          p(sprintf("%s on weekdays vs %s on weekends (Welch t = %.1f). It's a real gap but a small one: the business-lunch crowd tips slightly more, and weekend riders round to whole dollars more often.",
                    pct(wk$mean_tip_pct[1], 2), pct(wk$mean_tip_pct[2], 2), app$tests$weekend$t)))),
    div(class = "finding",
      div(class = "tag", "Insight 2", tags$b(pct(rt$mean_tip_pct[rt$rate_group == "Negotiated"]))),
      div(h3("Take away the meter and the 20% norm breaks"),
          p(sprintf("Negotiated fares tip %s vs %s on standard metered trips, and %s of negotiated trips leave no tip at all (Kruskal-Wallis χ² = %.0f).",
                    pct(rt$mean_tip_pct[rt$rate_group == "Negotiated"]), pct(rt$mean_tip_pct[rt$rate_group == "Standard"]),
                    pct(rt$share_zero_tip[rt$rate_group == "Negotiated"]), app$tests$rate$chi2)))),
    div(class = "finding",
      div(class = "tag", "Insight 3", tags$b(pct(db$mean_tip_pct[1]))),
      div(h3("Short trips get a flat-dollar floor, not a percentage"),
          p(sprintf("Trips under a mile tip %s of the fare and fall to %s by 3–5 miles, then plateau. A $1 tip on a $%.2f fare looks generous; it's really a minimum.",
                    pct(db$mean_tip_pct[1]), pct(db$mean_tip_pct[db$distance_bin == "3-5mi"]), db$mean_fare[1])))),
    div(class = "finding",
      div(class = "tag", "Model", tags$b(sprintf("%.2f", mm$rmse))),
      div(h3("A linear model predicts tips within about 60 cents"),
          p(sprintf("Test RMSE %.3f and MAE %.3f on %s held-out trips, R² = %.2f. Fare carries most of the signal; rate type and weekday adjust it.",
                    mm$rmse, mm$mae, big(mm$n_test), mm$r2_test))))
  )
)

## ---- Page 2: Insights ----------------------------------------------------------------
# Each insight tab = two plain, labeled bar charts + a two-part note:
#   "How to read it"  (what the chart shows)
#   "Why it matters"  (the takeaway, in plain English)
insights_page <- nav_panel(
  "Insights",
  div(class = "container-xxl py-3",
    navset_card_underline(
      nav_panel("1 · Weekday vs weekend",
        h2(class = "insight-title", "Weekday riders tip a little more, and only a little"),
        layout_columns(col_widths = c(5, 7),
          div(div(class = "eyebrow", "Average tip, as a % of the fare"), plotlyOutput("p_wk_pct", height = 280)),
          div(div(class = "eyebrow", "Average tip in dollars, by day of the week"), plotlyOutput("p_dow_amt", height = 280))
        ),
        uiOutput("ins1_text")
      ),
      nav_panel("2 · Rate type",
        h2(class = "insight-title", "Take away the meter and the 20% habit breaks"),
        layout_columns(col_widths = c(6, 6),
          div(div(class = "eyebrow", "Average tip, as a % of the fare"), plotlyOutput("p_rate_pct", height = 300)),
          div(div(class = "eyebrow", "Share of trips where the rider tipped $0"), plotlyOutput("p_rate_zero", height = 300))
        ),
        uiOutput("ins2_text")
      ),
      nav_panel("3 · Trip distance",
        h2(class = "insight-title", "Short trips get a flat-dollar tip, not a percentage"),
        layout_columns(col_widths = c(6, 6),
          div(div(class = "eyebrow", "Average tip, as a % of the fare"), plotlyOutput("p_dist_pct", height = 300)),
          div(div(class = "eyebrow", "Average tip in dollars"), plotlyOutput("p_dist_amt", height = 300))
        ),
        uiOutput("ins3_text")
      ),
      nav_panel("Explore your own trips",
        layout_sidebar(
          sidebar = sidebar(
            width = 260, title = "Pick the trips",
            radioButtons("f_day", "Day type", c("All days", "Weekday", "Weekend")),
            checkboxGroupInput("f_rate", "Rate type", rate_levels, selected = rate_levels),
            sliderInput("f_dist", "Trip distance (miles)", min = 0, max = 30, value = c(0, 30), step = 0.5),
            selectizeInput("f_month", "Months", choices = month_lab, selected = month_lab, multiple = TRUE,
                           options = list(plugins = list("remove_button"))),
            uiOutput("filter_count")
          ),
          h2(class = "insight-title", "How do the trips you picked compare with every trip?"),
          layout_columns(col_widths = c(4, 4, 4),
            div(div(class = "eyebrow", "Average tip, % of fare"), plotlyOutput("p_sel_pct", height = 240)),
            div(div(class = "eyebrow", "Average tip, dollars"), plotlyOutput("p_sel_amt", height = 240)),
            div(div(class = "eyebrow", "Trips with a $0 tip"), plotlyOutput("p_sel_zero", height = 240))
          ),
          div(class = "note-grid",
            div(class = "note", div(class = "note-k", "How to read it"),
                p("Dark bars are the trips picked on the left. Grey bars are all midday credit-card trips, for comparison. ",
                  "Try Negotiated only, or trips under 1 mile, and watch the tip rate move.")),
            div(class = "note", div(class = "note-k", "Where the numbers come from"),
                p("A 100,000-trip random sample of the cleaned data, so it responds instantly. ",
                  "The insight tabs and all statistical tests use the full ~2 million trips.")))
        )
      )
    )
  )
)

## ---- Page 3: Model -------------------------------------------------------------------
model_page <- nav_panel(
  "Model",
  div(class = "container-xxl py-3",
    layout_columns(col_widths = c(5, 7),
      card(
        card_header("Tip meter · predict a trip"),
        div(class = "meter", style = "--cols: 3;",
          div(class = "meter-top", span("Model 1 · lm()"), span(class = "flag", "PREDICTED")),
          div(class = "meter-windows",
            meter_window("Fare · $", "led_fare"),
            meter_window("Tip · $", "led_tip"),
            meter_window("Tip · %", "led_pct")
          ),
          uiOutput("meter_foot", class = "meter-foot")
        ),
        layout_columns(col_widths = c(6, 6), class = "mt-3",
          sliderInput("m_dist", "Distance (mi)", 0.2, 30, 3, step = 0.1),
          selectInput("m_rate", "Rate type", rate_levels),
          sliderInput("m_fare", "Fare ($)", 2.5, 150, 12, step = 0.5),
          checkboxInput("m_autofare", "Set fare from distance", TRUE),
          radioButtons("m_day", "Day", c("Weekday", "Weekend"), inline = TRUE),
          sliderInput("m_pax", "Passengers", 1, 6, 1, step = 1),
          numericInput("m_tolls", "Tolls ($)", 0, min = 0, max = 30, step = 0.5),
          selectInput("m_extra", "Extra surcharge ($)", c(0, 0.5, 1), selected = 0)
        )
      ),
      div(
        div(class = "stat-strip mb-3",
          div(div(class = "v pass", sprintf("%.2f", mm$rmse)), div(class = "k", "RMSE ($)")),
          div(div(class = "v pass", sprintf("%.2f", mm$mae)), div(class = "k", "MAE ($)")),
          div(div(class = "v", pct(mm$r2_test, 0)), div(class = "k", "Variation explained (R²)")),
          div(div(class = "v", big(mm$n_test)), div(class = "k", "Test trips"))
        ),
        div(class = "note mb-3", div(class = "note-k", "In plain English"),
          p(sprintf("On %s trips the model never saw, its predictions miss the real tip by %s on a typical trip (MAE). RMSE, which punishes big misses harder, is %s.",
                    big(mm$n_test), usd(mm$mae), usd(mm$rmse)))),
        card(card_header("What moves the predicted tip"),
             plotlyOutput("p_coef", height = 320),
             div(class = "note-grid px-3 pb-2",
               div(class = "note", div(class = "note-k", "How to read it"),
                   p("Each bar is how many dollars that factor adds (blue) or takes away (red) from the predicted tip, with everything else held the same. Rate types are compared with a JFK trip.")),
               div(class = "note", div(class = "note-k", "Why it matters"),
                   p(sprintf("The fare does the heavy lifting: every $1 of fare adds about %s, which is roughly the 15–20%% norm. A negotiated price is the biggest penalty of any factor, matching Insight 2.",
                             usd(beta[["fare_amount"]]))))))
      )
    ),
    navset_card_underline(
      title = "Is the model trustworthy?",
      nav_panel("Size of the misses",
        layout_columns(col_widths = c(7, 5),
          plotlyOutput("p_resid_hist", height = 300),
          div(class = "note", div(class = "note-k", "How to read it"),
            p("Each bar counts test trips by how far the prediction landed from the real tip. Bars at $0 are spot-on; left of zero means the model guessed too high, right means too low."),
            div(class = "note-k mt-2", "Why it matters"),
            p(textOutput("resid_share", inline = TRUE),
              " A few riders tip far more than any model could expect; those long tails are why RMSE sits above MAE.")))),
      nav_panel("Where it misses",
        layout_columns(col_widths = c(6, 6),
          div(div(class = "eyebrow", "Typical miss (MAE) by rate type"), plotlyOutput("p_err_rate", height = 280)),
          div(div(class = "eyebrow", "Typical miss (MAE) by trip distance"), plotlyOutput("p_err_dist", height = 280))),
        div(class = "note-grid",
          div(class = "note", div(class = "note-k", "How to read it"),
              p("Shorter bars are better: each bar is how far off the prediction is on a typical trip, in dollars.")),
          div(class = "note", div(class = "note-k", "Why it matters"),
              p(sprintf("Standard metered trips, %s of all trips, miss by just %s. Airport, negotiated and 10+ mile trips are harder: bigger fares, more variable tips, far fewer examples to learn from.",
                        pct(rt$n[rt$rate_group == "Standard"] / sum(rt$n), 0),
                        usd(app$model$err_by_rate$mae[app$model$err_by_rate$rate_group == "Standard"])))))),
      nav_panel("Assumption checks",
        layout_columns(col_widths = c(6, 6),
          div(div(class = "eyebrow", "Overlap between predictors (VIF)"), reactableOutput("t_vif"),
              p(class = "small-note mt-2", "VIF above 5 (red) means two inputs carry overlapping information. Fare and distance overlap because the meter prices by distance; predictions are unaffected, but those two coefficients should be read together.")),
          div(class = "note",
            div(class = "note-k", "Outliers: kept on purpose"),
            p(sprintf("%s training trips (%.1f%%) are flagged as influential (Cook's D > 4/n), and the largest tip is %s. They are real generous tips, not data errors; those were removed during cleaning. Dropping them would teach the model to under-predict generous riders.",
                      big(app$model$n_influential), 100 * app$model$n_influential / mm$n_train,
                      usd(app$model$top_tips$tip_amount[1]))),
            div(class = "note-k mt-2", "Other checks"),
            p("Misses are centered on zero, so the model isn't biased up or down. Misses get wider on expensive trips (uneven spread), and the tails are heavier than a bell curve. With 1.6 million training trips, the estimates and the test accuracy remain reliable."))))
    )
  )
)

## ---- Page 4: Ask the analysis (RAG) ----------------------------------------------------
ask_page <- nav_panel(
  "Ask the analysis",
  layout_sidebar(
    sidebar = sidebar(
      width = 290, title = "How answers are made",
      uiOutput("llm_status"),
      radioButtons("ask_mode", "Answer style",
                   c("Written answer (Llama 3.1)" = "auto", "Retrieved passages only" = "retrieval")),
      sliderInput("top_k", "Passages to retrieve (top k)", 1, 5, 3, step = 1),
      p(class = "small-note",
        sprintf("The knowledge base has %d passages of about 100 words from %d project documents. ",
                nrow(rag$chunks), rag$n_docs),
        "Your question is embedded, the closest passages are found with a flat L2 search, and the model answers only from them."),
      p(class = "small-note", sprintf("Search: %s.", backend_label(rag$backend)))
    ),
    div(class = "container-fluid",
      div(class = "eyebrow mb-1", "Ask in plain English"),
      div(class = "ask-box",
        textAreaInput("question", NULL, rows = 2, width = "100%",
                      placeholder = "e.g. Why do short trips tip a higher percentage?")),
      div(class = "d-flex gap-2 align-items-center mb-2",
          actionButton("ask", "Ask", class = "btn-ask px-4"),
          span(class = "small-note", "or press Ctrl/⌘ + Enter")),
      div(class = "chip-groups",
        lapply(names(suggested), function(g) div(class = "chip-group",
          div(class = "note-k", g),
          div(class = "chips", lapply(suggested[[g]], function(q) tags$button(
            class = "chip", type = "button", q,
            onclick = sprintf("Shiny.setInputValue('chip_q', %s, {priority: 'event'})",
                              jsonlite::toJSON(q, auto_unbox = TRUE)))))))),
      uiOutput("qa_history")
    )
  )
)

ui <- page_navbar(
  title = HTML('Midday Tips<span class="brand-sub">NYC Yellow Taxi · 2012</span>'),
  window_title = "Midday Tips · NYC Yellow Taxi 2012",
  theme = theme, header = head_tags, fillable = FALSE,
  overview_page, insights_page, model_page, ask_page
)

#####################################################################
# SERVER
#####################################################################

server <- function(input, output, session) {

  ## ---------------- Simple, labeled bar chart used throughout ----------------
  # Every value is printed on its bar so nobody has to read the axis.
  bar_chart <- function(labels, values, text, colors = COL$ink, horizontal = FALSE,
                        hover = text, suffix = "", prefix = "", max_y = NULL) {
    labels <- factor(labels, levels = labels)
    max_y  <- max_y %||% (max(values, na.rm = TRUE) * 1.22)
    if (horizontal) {
      plot_ly(x = values, y = labels, type = "bar", orientation = "h",
              marker = list(color = colors), text = text, textposition = "outside",
              textfont = list(family = "DM Mono", size = 13), cliponaxis = FALSE,
              hovertext = hover, hoverinfo = "text") |>
        style_plot(showlegend = FALSE,
                   xaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, range = c(0, max_y)),
                   yaxis = list(title = "", autorange = "reversed", tickfont = list(size = 13)),
                   margin = list(l = 10, r = 40, t = 10, b = 10))
    } else {
      plot_ly(x = labels, y = values, type = "bar",
              marker = list(color = colors), text = text, textposition = "outside",
              textfont = list(family = "DM Mono", size = 13), cliponaxis = FALSE,
              hovertext = hover, hoverinfo = "text") |>
        style_plot(showlegend = FALSE,
                   yaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, range = c(0, max_y)),
                   xaxis = list(title = "", tickfont = list(size = 13)))
    }
  }

  # Two-part plain-English note under each chart
  chart_note <- function(read, matters) {
    div(class = "note-grid",
        div(class = "note", div(class = "note-k", "How to read it"), p(read)),
        div(class = "note", div(class = "note-k", "Why it matters"), p(matters)))
  }

  ## ---------------- Insight 1 ----------------
  output$p_wk_pct <- renderPlotly({
    d <- wk |> arrange(is_weekend)
    bar_chart(ifelse(d$is_weekend, "Weekend", "Weekday"), 100 * d$mean_tip_pct,
              sprintf("%.2f%%", 100 * d$mean_tip_pct), colors = c(COL$ink, COL$slate),
              hover = sprintf("%s trips", big(d$n)))
  })

  output$p_dow_amt <- renderPlotly({
    d <- app$by_dow |> mutate(day = factor(as.character(pickup_dow), dow_levels)) |> arrange(day)
    bar_chart(as.character(d$day), d$mean_tip_amt, usd(d$mean_tip_amt),
              colors = ifelse(d$day %in% c("Sat", "Sun"), COL$slate, COL$ink),
              hover = sprintf("%s · %.2f%% of fare · %s trips", d$day, 100 * d$mean_tip_pct, big(d$n)))
  })

  output$ins1_text <- renderUI({
    chart_note(
      "Each bar is the average across every midday credit-card trip in 2012. Blue is a weekday, grey is the weekend. Taller means a bigger tip.",
      sprintf("Weekday riders tip %s of the fare versus %s on weekends, and about %s more per trip in dollars. The gap is real (Welch t-test, t = %.1f, p < 0.001) but small: under half a percentage point. The likely driver is who is riding. Weekday lunch trips skew business and commuter, often on an expense account; weekend trips skew personal and tourist.",
              pct(wk$mean_tip_pct[!wk$is_weekend], 2), pct(wk$mean_tip_pct[wk$is_weekend], 2),
              usd(wk$mean_tip_amt[!wk$is_weekend] - wk$mean_tip_amt[wk$is_weekend]), app$tests$weekend$t))
  })

  ## ---------------- Insight 2 ----------------
  rate_sorted <- app$by_rate |> arrange(desc(mean_tip_pct))

  output$p_rate_pct <- renderPlotly({
    d <- rate_sorted
    bar_chart(d$rate_group, 100 * d$mean_tip_pct, sprintf("%.1f%%", 100 * d$mean_tip_pct),
              colors = ifelse(d$rate_group == "Negotiated", COL$led, COL$ink), horizontal = TRUE,
              hover = sprintf("%s · %s trips · avg fare %s", d$rate_group, big(d$n), usd(d$mean_fare)))
  })

  output$p_rate_zero <- renderPlotly({
    d <- rate_sorted
    bar_chart(d$rate_group, 100 * d$share_zero_tip, sprintf("%.1f%%", 100 * d$share_zero_tip),
              colors = ifelse(d$rate_group == "Negotiated", COL$led, COL$slate), horizontal = TRUE,
              hover = sprintf("%s · %s trips", d$rate_group, big(d$n)))
  })

  output$ins2_text <- renderUI({
    s <- rate_sorted
    chart_note(
      "Rate type is how the fare was set: the standard meter, a flat airport fare (JFK, Newark), the suburban rate (Nassau/Westchester), or a price negotiated with the driver up front. Red marks the negotiated fares.",
      sprintf("With a meter running, riders land near the familiar 20%%: standard trips average %s. Negotiated fares drop to %s, and %s of those riders leave nothing at all, about 1 in 5, versus %s on standard trips (Kruskal-Wallis test, p < 0.001). No meter, no anchor: a price agreed up front reads as all-in.",
              pct(s$mean_tip_pct[s$rate_group == "Standard"]), pct(s$mean_tip_pct[s$rate_group == "Negotiated"]),
              pct(s$share_zero_tip[s$rate_group == "Negotiated"]), pct(s$share_zero_tip[s$rate_group == "Standard"])))
  })

  ## ---------------- Insight 3 ----------------
  output$p_dist_pct <- renderPlotly({
    bar_chart(as.character(db$distance_bin), 100 * db$mean_tip_pct, sprintf("%.1f%%", 100 * db$mean_tip_pct),
              colors = ifelse(db$distance_bin == "0-1mi", COL$medallion, COL$ink),
              hover = sprintf("%s · %s trips · avg fare %s", db$distance_bin, big(db$n), usd(db$mean_fare)))
  })

  output$p_dist_amt <- renderPlotly({
    bar_chart(as.character(db$distance_bin), db$mean_tip_amt, usd(db$mean_tip_amt), colors = COL$slate,
              hover = sprintf("%s · avg fare %s", db$distance_bin, usd(db$mean_fare)))
  })

  output$ins3_text <- renderUI({
    chart_note(
      "Trips are grouped by distance, from under 1 mile on the left to 20+ miles on the right. The left chart is the tip as a share of the fare; the right chart is the same tips in dollars.",
      sprintf("Trips under a mile post the highest tip rate (%s), which falls to %s by 3–5 miles and then levels off near 19–20%%. Short-trip riders aren't more generous. The average fare under a mile is only %s, so a flat $1 tip already reads as %.0f%%. Riders are tipping a minimum, not doing the math. In dollars, tips climb steadily with distance, from %s to %s.",
              pct(db$mean_tip_pct[1]), pct(db$mean_tip_pct[db$distance_bin == "3-5mi"]), usd(db$mean_fare[1]),
              100 / db$mean_fare[1], usd(db$mean_tip_amt[1]), usd(db$mean_tip_amt[nrow(db)])))
  })

  ## ---------------- Explore your own trips ----------------
  filtered <- reactive({
    d <- ex |>
      filter(!is.na(rate_group), rate_group %in% input$f_rate,
             trip_distance >= input$f_dist[1],
             trip_distance <= ifelse(input$f_dist[2] >= 30, Inf, input$f_dist[2]),
             pickup_month %in% input$f_month)
    if (input$f_day == "Weekday") d <- filter(d, !is_weekend)
    if (input$f_day == "Weekend") d <- filter(d, is_weekend)
    d
  })

  output$filter_count <- renderUI({
    n <- nrow(filtered())
    p(class = "num", style = "font-size:.9rem;", sprintf("%s trips picked", big(n)),
      if (n < 100) span(class = "text-danger d-block small", "Too few trips for a reliable average. Widen the filters."))
  })

  sel_vs_all <- function(f, fmt) {
    d <- filtered()
    validate(need(nrow(d) > 0, "No trips match. Widen the filters."))
    vals <- c(f(d), f(ex |> filter(!is.na(rate_group))))
    bar_chart(c("Your trips", "All trips"), vals, fmt(vals), colors = c(COL$ink, "#BFC5CC"))
  }
  output$p_sel_pct  <- renderPlotly(sel_vs_all(function(d) 100 * mean(d$tip_percentage), function(v) sprintf("%.1f%%", v)))
  output$p_sel_amt  <- renderPlotly(sel_vs_all(function(d) mean(d$tip_amount), usd))
  output$p_sel_zero <- renderPlotly(sel_vs_all(function(d) 100 * mean(d$tip_amount == 0), function(v) sprintf("%.1f%%", v)))

  ## ---------------- Model page ----------------
  observeEvent(list(input$m_dist, input$m_rate, input$m_autofare), {
    if (isTRUE(input$m_autofare)) {
      updateSliderInput(session, "m_fare", value = typical_fare(input$m_dist, input$m_rate))
    }
  })

  meter_pred <- reactive({
    tip <- predict_tip(input$m_dist, input$m_fare, input$m_day == "Weekend", input$m_rate,
                       input$m_pax, input$m_tolls %||% 0, as.numeric(input$m_extra))
    list(tip = tip, pct = tip / input$m_fare)
  })
  output$led_fare <- renderUI(span(class = "led tick", sprintf("%.2f", input$m_fare)))
  output$led_tip  <- renderUI(span(class = "led tick", sprintf("%.2f", meter_pred()$tip)))
  output$led_pct  <- renderUI(span(class = "led tick", sprintf("%.1f", 100 * meter_pred()$pct)))
  output$meter_foot <- renderUI({
    sprintf("%s · %s · %.1f MI · TYPICAL MISS ±$%.2f",
            toupper(input$m_rate), toupper(input$m_day), input$m_dist, mm$mae)
  })

  output$p_coef <- renderPlotly({
    lab <- c(fare_amount = "Each $1 of fare", trip_distance = "Each mile", tolls_amount = "Each $1 of tolls",
             extra = "Each $1 surcharge", passenger_count = "Each extra passenger", is_weekendTRUE = "Weekend trip",
             rate_groupNewark = "Newark fare", rate_groupStandard = "Standard meter",
             `rate_groupNassau/Westchester` = "Nassau/Westchester", rate_groupNegotiated = "Negotiated fare")
    d <- app$model$coef |> filter(term %in% names(lab)) |>
      mutate(label = lab[term]) |> arrange(desc(estimate))
    rng <- c(min(0, d$estimate) * 1.25, max(d$estimate) + 0.45)
    plot_ly(x = d$estimate, y = factor(d$label, d$label), type = "bar", orientation = "h",
            marker = list(color = ifelse(d$estimate < 0, COL$led, COL$ink)),
            text = sprintf("%+.2f", d$estimate), textposition = "outside", cliponaxis = FALSE,
            textfont = list(family = "DM Mono", size = 12),
            hovertext = sprintf("%s: %+.3f dollars", d$label, d$estimate), hoverinfo = "text") |>
      style_plot(showlegend = FALSE,
                 xaxis = list(title = "Dollars added to the predicted tip", range = rng, tickprefix = "$",
                              zeroline = TRUE, zerolinecolor = COL$slate),
                 yaxis = list(title = "", autorange = "reversed"))
  })

  output$p_resid_hist <- renderPlotly({
    r <- app$diag_sample$resid
    br <- seq(-5, 5, by = 0.5)
    h <- hist(pmin(pmax(r, -4.99), 4.99), breaks = br, plot = FALSE)
    lbl <- sprintf("%+.1f", h$mids)
    plot_ly(x = h$mids, y = 100 * h$counts / sum(h$counts), type = "bar",
            marker = list(color = ifelse(abs(h$mids) < 0.5, COL$ink, "#9AA3AE")),
            hovertext = sprintf("Missed by $%.2f to $%.2f · %.1f%% of trips", h$breaks[-length(h$breaks)], h$breaks[-1],
                                100 * h$counts / sum(h$counts)), hoverinfo = "text") |>
      style_plot(showlegend = FALSE,
                 xaxis = list(title = "Real tip minus predicted tip ($) · ends include anything beyond ±$5", tickprefix = "$"),
                 yaxis = list(title = "% of test trips", ticksuffix = "%"))
  })
  output$resid_share <- renderText({
    r <- app$diag_sample$resid
    sprintf("%s of test predictions land within 50 cents of the real tip, and %s within $1.",
            pct(mean(abs(r) <= 0.5), 0), pct(mean(abs(r) <= 1), 0))
  })

  err_bar <- function(d, x) {
    bar_chart(as.character(d[[x]]), d$mae, usd(d$mae), colors = COL$slate,
              hover = sprintf("RMSE %s · %s test trips", usd(d$rmse), big(d$n)),
              max_y = max(d$mae) * 1.25)
  }
  output$p_err_rate <- renderPlotly(err_bar(app$model$err_by_rate |>
    mutate(rate_group = factor(rate_group, rate_levels)) |> arrange(rate_group), "rate_group"))
  output$p_err_dist <- renderPlotly(err_bar(app$model$err_by_dist, "distance_bin"))
  output$t_vif <- renderReactable({
    v <- app$model$vif
    reactable(data.frame(Predictor = v$term, GVIF = round(v$GVIF, 2), Df = v$Df,
                         `Adj. GVIF` = round(v[["GVIF^(1/(2*Df))"]], 2), check.names = FALSE),
              compact = TRUE, borderless = TRUE,
              columns = list(GVIF = colDef(style = function(x) if (x > 5) list(color = COL$led, fontWeight = 600))))
  })

  ## ---------------- Ask the analysis (RAG) ----------------
  history <- reactiveVal(list())

  output$llm_status <- renderUI({
    invalidateLater(15000)
    ok <- has_model(ollama_models(), LLM_MODEL)
    div(class = "callout mb-3", style = if (!ok) "border-left-color:#6B7480;",
        if (ok) tagList(tags$b("Llama 3.1 is running."), " Answers are written by a local LLM from the retrieved passages.")
        else tagList(tags$b("LLM offline."), " Showing retrieved passages only. Start it with ", tags$code("ollama serve"), "."))
  })

  run_question <- function(q) {
    q <- trimws(q)
    if (!nzchar(q)) return(invisible())
    res <- withProgress(message = "Searching the project notes…", value = 0.3, {
      setProgress(0.5, detail = if (input$ask_mode == "auto") "Writing an answer with Llama 3.1" else NULL)
      answer_question(rag, q, top_k = input$top_k, mode = input$ask_mode)
    })
    history(c(list(res), history()))
    updateTextAreaInput(session, "question", value = "")
  }
  observeEvent(input$ask, run_question(input$question))
  observeEvent(input$chip_q, {
    updateTextAreaInput(session, "question", value = input$chip_q)
    run_question(input$chip_q)
  })

  output$qa_history <- renderUI({
    h <- history()
    if (!length(h)) {
      return(div(class = "empty-state",
        tags$b("Ask about the findings, the model, or how the data was handled."),
        p(class = "mb-0 mt-1", "Try one of the questions above. Answers cite the project document and passage they came from. ",
          "The bot answers only from this project, so a question it can't ground (say, about boroughs) gets a plain “not analyzed”.")))
    }
    lapply(h, function(r) {
      ans_html <- if (r$mode == "llm") HTML(markdown_html(r$answer)) else
        tagList(p(class = "muted small mb-1", "Retrieved passages (no LLM), as in Part 1 of the class notebook:"),
                tags$blockquote(class = "mb-0", style = "font-size:.95rem;", r$answer))
      div(class = "qa",
        div(class = "q", span(r$question),
            span(class = "meta",
                 span(class = paste("badge-mode", if (r$mode == "llm") "badge-llm" else "badge-ret"),
                      if (r$mode == "llm") "Llama 3.1 8B" else "Retrieval only"),
                 sprintf("  %.1fs", r$latency_sec))),
        div(class = "a", ans_html),
        if (r$mode == "llm") {
          if (length(r$ungrounded) == 0)
            div(class = "grounded ok", "✓ Grounded: every number in this answer appears in the sources below")
          else
            div(class = "grounded warn", sprintf("⚠ Check this answer: %s not found in the sources",
                                                 paste(format(r$ungrounded, big.mark = ","), collapse = ", ")))
        },
        div(class = "src",
          tags$details(
            tags$summary(sprintf("Sources · top %d passages", nrow(r$retrieved))),
            lapply(seq_len(nrow(r$retrieved)), function(i) {
              x <- r$retrieved[i, ]
              div(class = "mt-2",
                span(class = "fn", sprintf("#%d  %s, Chunk %d", x$rank, x$file_name, x$chunk_id)),
                span(class = "simbar", style = sprintf("width:%dpx;", round(80 * max(0, x$similarity)))),
                span(class = "num small muted", sprintf("cos %.2f · L2 %.2f", x$similarity, x$distance)),
                div(class = "small", x$text))
            })
          )
        )
      )
    })
  })

}

shinyApp(ui, server)
