# ==============================================================================
# NYKAA MARKETING INTELLIGENCE DASHBOARD
# Menus: Dataset | Univariate | Bivariate | Multivariate | Methodology & Guide
#
# Needs  : nykaa_campaign_data.csv in the same folder as this file
# Packages: shiny, shinydashboard, plotly, dplyr, lubridate, DT, base64enc
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(plotly)
  library(dplyr)
  library(lubridate)
  library(DT)
})

# ------------------------------------------------------------------------------
# 1. DATA LOADING & PREPARATION
# ------------------------------------------------------------------------------
csv_candidates <- c("nykaa_campaign_data.csv", "nykaa_campaign_data_1.csv")
csv_path <- csv_candidates[file.exists(csv_candidates)][1]
if (is.na(csv_path)) {
  stop("Could not find nykaa_campaign_data.csv in the app folder.")
}

raw_df <- read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE)

CHANNELS <- c("Email", "Facebook", "Google", "Instagram", "WhatsApp", "YouTube")

# One canonical, order-free label per channel combination:
# "Google, WhatsApp" and "WhatsApp, Google" both become "Google, WhatsApp".
canonical_channels <- function(x) {
  vapply(strsplit(x, ","), function(parts) {
    parts <- trimws(parts)
    paste(sort(unique(parts[parts != ""])), collapse = ", ")
  }, character(1))
}

camp <- raw_df %>%
  mutate(
    Launch_Date    = dmy(Date),
    Campaign_Spend = Acquisition_Cost * Conversions,
    Campaign_ROI   = ifelse(Campaign_Spend > 0, (Revenue - Campaign_Spend) / Campaign_Spend, NA_real_),
    Channel_Combo  = canonical_channels(Channel_Used),
    Num_Channels   = lengths(strsplit(Channel_Combo, ", ", fixed = TRUE)),
    Channels_Label = paste(Num_Channels, ifelse(Num_Channels == 1, "channel", "channels"))
  )

# Multi-hot channel flags (one TRUE/FALSE column per channel)
for (ch in CHANNELS) {
  camp[[paste0("ch_", ch)]] <- grepl(ch, camp$Channel_Used, fixed = TRUE)
}

# ------------------------------------------------------------------------------
# 2. FORMATTING HELPERS
# ------------------------------------------------------------------------------
fmt_int <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

fmt_inr <- function(x) {
  if (is.na(x)) {
    return("-")
  }
  if (abs(x) >= 1e7) {
    paste0("\u20B9", format(round(x / 1e7, 2), big.mark = ",", nsmall = 2), " Cr")
  } else if (abs(x) >= 1e5) {
    paste0("\u20B9", format(round(x / 1e5, 2), nsmall = 2), " L")
  } else {
    paste0("\u20B9", format(round(x), big.mark = ","))
  }
}

fmt_compact <- function(x) {
  vapply(x, function(v) {
    if (v >= 1e9) {
      sprintf("%.2fB", v / 1e9)
    } else if (v >= 1e6) {
      sprintf("%.1fM", v / 1e6)
    } else if (v >= 1e3) {
      sprintf("%.1fK", v / 1e3)
    } else {
      sprintf("%.0f", v)
    }
  }, character(1))
}

# ------------------------------------------------------------------------------
# 3. PRE-COMPUTED PORTFOLIO NUMBERS (data is static, so compute once at start-up)
# ------------------------------------------------------------------------------
TOT <- list(
  campaigns = nrow(camp),
  spend     = sum(camp$Campaign_Spend),
  revenue   = sum(camp$Revenue),
  conv      = sum(camp$Conversions),
  imp       = sum(camp$Impressions),
  clicks    = sum(camp$Clicks),
  leads     = sum(camp$Leads)
)
TOT$roi        <- (TOT$revenue - TOT$spend) / TOT$spend   # net return ratio (not %)
TOT$cpa        <- TOT$spend / TOT$conv                    # weighted cost per conversion
TOT$overall_cr <- TOT$conv / TOT$imp * 100                # impressions -> conversions (%)

last_launch  <- max(camp$Launch_Date, na.rm = TRUE)
first_launch <- min(camp$Launch_Date, na.rm = TRUE)
DATE_RANGE   <- sprintf("%s to %s", format(first_launch, "%b %Y"), format(last_launch, "%b %Y"))

# Funnel table
FUNNEL <- tibble(
  Stage = c("Impressions", "Clicks", "Leads", "Conversions"),
  Value = c(TOT$imp, TOT$clicks, TOT$leads, TOT$conv)
) %>%
  mutate(
    Prev_Rate = Value / lag(Value) * 100,
    Overall   = Value / first(Value) * 100,
    Hover     = ifelse(
      is.na(Prev_Rate),
      sprintf("<b>%s</b><br>%s", Stage, fmt_int(Value)),
      sprintf("<b>%s</b><br>%s<br>%.2f%% of previous stage<br>%.2f%% of impressions",
              Stage, fmt_int(Value), Prev_Rate, Overall)
    ),
    Label     = fmt_compact(Value)
  )

# Monthly table (the last month is flagged if the data stops before month-end)
MONTHLY <- camp %>%
  filter(!is.na(Launch_Date)) %>%
  mutate(Month = floor_date(Launch_Date, "month")) %>%
  group_by(Month) %>%
  summarise(
    Campaigns = n(),
    Spend     = sum(Campaign_Spend),
    Revenue   = sum(Revenue),
    .groups   = "drop"
  ) %>%
  arrange(Month) %>%
  mutate(
    ROI        = (Revenue - Spend) / Spend,
    Partial    = Month == max(Month) & last_launch < ceiling_date(last_launch, "month") - days(3),
    Label      = paste0(format(Month, "%b %Y"), ifelse(Partial, "*", "")),
    Revenue_Cr = Revenue / 1e7,
    Spend_Cr   = Spend / 1e7
  )

# Channel footprint: in how many campaigns does each channel appear?
CH_FOOT <- tibble(
  Channel   = CHANNELS,
  Campaigns = vapply(CHANNELS, function(ch) sum(camp[[paste0("ch_", ch)]]), numeric(1))
)

# Data dictionary
COLUMN_NOTES <- c(
  Campaign_ID      = "Unique campaign identifier",
  Campaign_Type    = "Marketing format (Email, Influencer, Paid Ads, SEO, Social Media)",
  Target_Audience  = "Audience the campaign was aimed at",
  Duration         = "Campaign length in days",
  Channel_Used     = "Channels used (1 to 3, order carries no meaning)",
  Impressions      = "Times the campaign was shown",
  Clicks           = "Clicks received",
  Leads            = "Clickers who became leads",
  Conversions      = "Leads who purchased",
  Revenue          = "Revenue generated (Rs)",
  Acquisition_Cost = "Cost per conversion (Rs); Spend = Acquisition_Cost x Conversions",
  ROI              = "Net return ratio (Revenue - Spend) / Spend, as given in the CSV",
  Language         = "Campaign language",
  Engagement_Score = "(Clicks + Leads + Conversions) / Impressions x 100 (verified formula)",
  Customer_Segment = "Segment of the customers reached",
  Date             = "Launch date (dd-mm-yyyy)"
)

DICT <- tibble(
  Column      = names(raw_df),
  Type        = vapply(raw_df, function(x) class(x)[1], character(1)),
  Missing     = vapply(raw_df, function(x) sum(is.na(x) | as.character(x) == ""), numeric(1)),
  Example     = vapply(raw_df, function(x) as.character(x[1]), character(1)),
  Description = unname(COLUMN_NOTES[names(raw_df)])
)

# Data-quality checks
n_missing_cells <- sum(DICT$Missing)
n_dup_ids       <- sum(duplicated(camp$Campaign_ID))
roi_gap         <- max(abs(camp$Campaign_ROI - camp$ROI), na.rm = TRUE)
partial_month   <- any(MONTHLY$Partial)

# ------------------------------------------------------------------------------
# 4. KEY OBSERVATIONS (each one is new information, not a repeat of a KPI/chart)
# ------------------------------------------------------------------------------
neg_roi_share <- mean(camp$Campaign_ROI < 0, na.rm = TRUE) * 100
rev_sorted    <- sort(camp$Revenue, decreasing = TRUE)
top10_share   <- sum(rev_sorted[seq_len(ceiling(0.10 * length(rev_sorted)))]) / sum(rev_sorted) * 100

complete_months <- MONTHLY %>% filter(!Partial)
roi_month_min   <- min(complete_months$ROI)
roi_month_max   <- max(complete_months$ROI)

# ------------------------------------------------------------------------------
# 5. THEME & UI HELPERS
# ------------------------------------------------------------------------------
nyk_plot <- function(p, ...) {
  p %>%
    layout(
      font          = list(family = "Inter, sans-serif", size = 11, color = "#4A4449"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      ...
    ) %>%
    config(
      displayModeBar = "hover",
      displaylogo = FALSE,
      toImageButtonOptions = list(format = "png", filename = "nykaa_plot", scale = 2)
    )
}

kpi_card <- function(label, value, sub, icon_name) {
  div(
    class = "kpi-card",
    div(class = "kpi-top", span(class = "kpi-label", label), span(class = "kpi-icon", icon(icon_name))),
    div(class = "kpi-value", value),
    div(class = "kpi-sub", sub)
  )
}

# subtitle can be plain text or any HTML tag (e.g. a row of chips)
panel_card <- function(title, subtitle = NULL, ..., right = NULL) {
  sub_tag <- if (is.null(subtitle)) {
    NULL
  } else if (is.character(subtitle)) {
    p(subtitle, class = "panel-sub")
  } else {
    div(class = "panel-sub", subtitle)
  }
  div(
    class = "panel-card",
    div(class = "panel-head", div(h4(title, class = "panel-title"), sub_tag), right),
    ...
  )
}

obs_item <- function(icon_name, title, text) {
  div(
    class = "obs-item",
    span(class = "obs-icon", icon(icon_name)),
    div(strong(title), p(text))
  )
}

check_chip <- function(ok, text) {
  span(class = paste("qa-chip", if (ok) "qa-ok" else "qa-warn"), icon(if (ok) "check" else "bolt"), text)
}

# "Show insights" tick box, and the text area that appears only while it is ticked
insight_box   <- function(id) checkboxInput(id, "Show insights", value = FALSE)
insight_panel <- function(id, out_id) conditionalPanel(paste0("input.", id), uiOutput(out_id))

# Colours shared by the heatmaps (low = pale rose, high = deep plum) and the donut chart
HEAT_SCALE <- list(c(0, "#FBEFF3"), c(0.5, "#C65378"), c(1, "#4A2A55"))
DONUT_COLS <- c("#C65378", "#5A4260", "#E8A33D", "#7B5A80", "#4FA3A5", "#9D5C75")

# Heatmap coloured by the actual value, with a low-to-high colour bar.
# val / cell_txt / hover are matrices (rows x columns); colorbar_fmt sets the bar's number format.
nyk_heatmap <- function(val, cell_txt, hover, xtitle, left_margin, colorbar_fmt, show_numbers = FALSE) {
  rows <- rownames(val)
  cols <- colnames(val)
  lo <- min(val, na.rm = TRUE)
  hi <- max(val, na.rm = TRUE)
  if (hi - lo < 1e-9) hi <- lo + 1e-9
  
  anns <- list()
  if (isTRUE(show_numbers)) {
    for (i in seq_along(rows)) {
      for (j in seq_along(cols)) {
        if (is.na(val[i, j])) next
        frac <- (val[i, j] - lo) / (hi - lo)
        anns[[length(anns) + 1]] <- list(
          x = cols[j], y = rows[i], text = cell_txt[i, j], showarrow = FALSE,
          xref = "x", yref = "y",
          font = list(size = 11, color = if (frac > 0.45) "#FFFFFF" else "#302B30")
        )
      }
    }
  }
  
  plot_ly(
    x = cols, y = rows, z = matrix(as.numeric(val), nrow = length(rows)), type = "heatmap",
    colorscale = HEAT_SCALE, zmin = lo, zmax = hi, xgap = 1, ygap = 1,
    showscale = TRUE,
    colorbar = c(list(title = "", thickness = 12, len = 0.95, outlinewidth = 0, ticks = ""), colorbar_fmt),
    text = hover, hoverinfo = "text"
  ) %>%
    nyk_plot(
      margin = list(l = left_margin, r = 10, t = 5, b = 55),
      annotations = anns,
      xaxis = list(title = xtitle, categoryorder = "array", categoryarray = cols),
      yaxis = list(title = "", categoryorder = "array", categoryarray = rows, autorange = "reversed")
    )
}

# ==============================================================================
# PAGE 2 : CAMPAIGN & AUDIENCE PROFILE   (drop-in block)
#
# Needs from page 1 (already defined above this block in the combined file):
#   camp, CHANNELS, fmt_int(), fmt_inr(), fmt_compact(), nyk_plot(), panel_card()
#
# Contents:
#   - PAGE2_CSS     : extra styles (add inside tags$head)
#   - page2_ui()    : the tab pane for page 2 (replaces the placeholder panel)
#   - page2_server(): all outputs for page 2 (call inside server())
# ==============================================================================

# ------------------------------------------------------------------------------
# P2.1  Data: per-campaign funnel rates (page 1 data frame stays untouched)
# ------------------------------------------------------------------------------
camp2 <- camp %>%
  mutate(
    CTR_pct       = Clicks / Impressions * 100,
    Lead_Rate_pct = ifelse(Clicks > 0, Leads / Clicks * 100, NA_real_),
    Conv_Rate_pct = ifelse(Leads > 0, Conversions / Leads * 100, NA_real_),
    Yield_pct     = Conversions / Impressions * 100
  )

P2_N <- nrow(camp2)

# ------------------------------------------------------------------------------
# P2.2  Definitions used by the three sections
# ------------------------------------------------------------------------------

# Section A: variables for the distribution explorer
P2_VARS <- list(
  Duration         = list(label = "Campaign duration (days)",       kind = "days"),
  Impressions      = list(label = "Impressions",                    kind = "count"),
  Clicks           = list(label = "Clicks",                         kind = "count"),
  Leads            = list(label = "Leads",                          kind = "count"),
  Conversions      = list(label = "Conversions",                    kind = "count"),
  Revenue          = list(label = "Revenue (\u20B9)",               kind = "inr"),
  Acquisition_Cost = list(label = "Acquisition cost (\u20B9)",      kind = "inr"),
  ROI              = list(label = "ROI (\u00D7)",             kind = "ratio"),
  CTR_pct          = list(label = "Click-through rate (CTR, %)",         kind = "pct"),
  Lead_Rate_pct    = list(label = "Lead rate (% of clicks)",        kind = "pct"),
  Conv_Rate_pct    = list(label = "Conversion rate (% of leads)",   kind = "pct")
)
P2_VAR_CHOICES <- setNames(names(P2_VARS), vapply(P2_VARS, function(v) v$label, character(1)))

# Section C: groups and measures for the comparison chart
P2_GROUPS <- c(
  "Customer Segment"      = "Customer_Segment",
  "Target Audience"       = "Target_Audience",
  "Campaign Type"         = "Campaign_Type",
  "Language"              = "Language",
  "Channels per campaign" = "Channels_Label"
)

# Rate measures have num/den (pooled rate = sum(num) / sum(den));
# the others use the median of the per-campaign value in `col`.
P2_MEASURES <- list(
  CTR_pct          = list(label = "Click-through rate (CTR, %)",              col = "CTR_pct",       num = "Clicks",      den = "Impressions", kind = "pct"),
  Lead_Rate_pct    = list(label = "Lead rate (% of clicks)",             col = "Lead_Rate_pct", num = "Leads",       den = "Clicks",      kind = "pct"),
  Conv_Rate_pct    = list(label = "Conversion rate (% of leads)",        col = "Conv_Rate_pct", num = "Conversions", den = "Leads",       kind = "pct"),
  Yield_pct        = list(label = "Overall yield (% of impressions)",    col = "Yield_pct",     num = "Conversions", den = "Impressions", kind = "pct"),
  Impressions      = list(label = "Impressions per campaign (median)",   col = "Impressions",   kind = "count"),
  Conversions      = list(label = "Conversions per campaign (median)",   col = "Conversions",   kind = "count")
)
P2_MEASURE_CHOICES <- setNames(names(P2_MEASURES), vapply(P2_MEASURES, function(m) m$label, character(1)))

P2_CACHE <- new.env(parent = emptyenv())   # bootstrap results are cached per (group, measure)

# ------------------------------------------------------------------------------
# P2.3  Helper functions
# ------------------------------------------------------------------------------

# Format one number according to the kind of variable
p2_fmt <- function(x, kind) {
  switch(kind,
         days  = paste(format(round(x, 1), nsmall = 1), "days"),
         count = fmt_compact(x),
         inr   = fmt_inr(x),
         ratio = sprintf("%.2f\u00D7", x),
         pct   = sprintf("%.2f%%", x),
         as.character(round(x, 2))
  )
}

# Shape of a distribution from skewness and excess kurtosis
p2_shape <- function(x) {
  m    <- mean(x)
  s2   <- mean((x - m)^2)
  skew <- mean((x - m)^3) / s2^1.5
  kurt <- mean((x - m)^4) / s2^2 - 3
  label <- if (abs(skew) < 0.3 && kurt < -1) {
    "close to uniform"
  } else if (skew >= 1) {
    "strongly right-skewed"
  } else if (skew >= 0.4) {
    "moderately right-skewed"
  } else if (skew <= -0.4) {
    "left-skewed"
  } else {
    "roughly symmetric"
  }
  list(skew = skew, kurt = kurt, label = label)
}

p2_tick_text <- function(v, kind) {
  txt <- fmt_compact(v)
  if (kind == "inr") paste0("\u20B9", txt) else txt
}

# Pooled rate (or median) per group with 95% bootstrap intervals,
p2_group_stats <- function(grp, meas, B = 400L) {
  key <- paste(grp, meas, sep = "|")
  if (exists(key, envir = P2_CACHE, inherits = FALSE)) {
    return(get(key, envir = P2_CACHE, inherits = FALSE))
  }
  
  m      <- P2_MEASURES[[meas]]
  pooled <- !is.null(m$num)
  d      <- camp2[!is.na(camp2[[grp]]), ]
  g      <- as.character(d[[grp]])
  idx_by <- split(seq_len(nrow(d)), g)
  
  set.seed(7)
  rows <- lapply(names(idx_by), function(nm) {
    ii <- idx_by[[nm]]
    n  <- length(ii)
    if (pooled) {
      num <- d[[m$num]][ii]
      den <- d[[m$den]][ii]
      est <- sum(num) / sum(den) * 100
      bs  <- replicate(B, {
        s <- sample.int(n, n, replace = TRUE)
        sum(num[s]) / sum(den[s]) * 100
      })
    } else {
      v   <- d[[m$col]][ii]
      est <- median(v)
      bs  <- replicate(B, median(v[sample.int(n, n, replace = TRUE)]))
    }
    data.frame(
      Group = nm, n = n, Estimate = est,
      Lo = unname(quantile(bs, 0.025)), Hi = unname(quantile(bs, 0.975)),
      stringsAsFactors = FALSE
    )
  })
  stats <- do.call(rbind, rows)
  
  overall <- if (pooled) sum(d[[m$num]]) / sum(d[[m$den]]) * 100 else median(d[[m$col]], na.rm = TRUE)
  
  res <- list(stats = stats, overall = overall, meta = m, pooled = pooled)
  assign(key, res, envir = P2_CACHE)
  res
}

# ------------------------------------------------------------------------------
# P2.4  Extra CSS (add inside tags$head)
# ------------------------------------------------------------------------------
PAGE2_CSS <- tags$style(HTML("
  .ctrl-row { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; justify-content: flex-end; }
  .ctrl-row .form-check { margin: 0; font-size: 12px; white-space: nowrap; }
  .ctrl-label { font-size: 12px; font-weight: 600; color: var(--muted); white-space: nowrap; }
  .stat-badge {
    display: inline-block; font-size: 11.5px; font-weight: 600; padding: 4px 11px;
    border-radius: 999px; margin: 2px 0 6px 0;
  }
  .stat-off { background: var(--rose-pale); color: var(--title); }
  .stat-on  { background: var(--rose); color: #fff; }
  .dl-row { display: flex; justify-content: flex-end; margin-top: 8px; }
"))

# ------------------------------------------------------------------------------
# P2.5  User interface for page 2
# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# P2.6  Server logic for page 2 (call page2_server(input, output, session))
# ------------------------------------------------------------------------------
page2_server <- function(input, output, session) {
  
  # ============================ Section A ============================
  p2_x <- reactive({
    req(input$p2_var)
    x <- camp2[[input$p2_var]]
    x[is.finite(x)]
  })
  
  # Log scale only makes sense when every value is positive
  p2_use_log <- reactive({
    isTRUE(input$p2_log_x) && min(p2_x()) > 0
  })
  
  # Exact bin layout for the chosen number of bins
  p2_bins <- reactive({
    req(input$p2_bins)
    z <- if (p2_use_log()) log10(p2_x()) else p2_x()
    n <- as.integer(input$p2_bins)
    lo <- min(z)
    hi <- max(z)
    whole <- !p2_use_log() && all(z == round(z)) && (hi - lo) < 100
    if (whole) {
      # few whole-number values (e.g. days): each bar covers the same number of values
      size  <- ceiling((hi - lo + 1) / n)
      start <- lo - 0.5
      bars  <- ceiling((hi - lo + 1) / size)
    } else {
      size  <- (hi - lo) / n * (1 + 1e-9)
      start <- lo
      bars  <- n
    }
    list(start = start, end = start + size * bars, size = size, bars = bars, n = n, whole = whole)
  })
  
  output$p2_dist_plot <- renderPlotly({
    x    <- p2_x()
    meta <- P2_VARS[[input$p2_var]]
    use_log <- p2_use_log()
    
    tr  <- function(z) if (use_log) log10(z) else z
    med <- median(x)
    mu  <- mean(x)
    
    xaxis <- list(
      title = paste0(meta$label, if (use_log) " (log scale)" else ""),
      gridcolor = "#F0E8EC", zeroline = FALSE
    )
    if (use_log) {
      tv <- 10^(floor(log10(min(x))):ceiling(log10(max(x))))
      xaxis$tickvals <- log10(tv)
      xaxis$ticktext <- p2_tick_text(tv, meta$kind)
    } else if (meta$kind %in% c("count", "inr")) {
      xaxis$tickformat <- ".2s"
    }
    
    bins <- p2_bins()
    ys   <- seq(0, 1, length.out = 101)   # many points, so the whole line responds to hover
    med_txt <- paste("Median:", p2_fmt(med, meta$kind))
    mu_txt  <- paste("Mean:", p2_fmt(mu, meta$kind))
    
    plot_ly() %>%
      add_histogram(
        x = tr(x), autobinx = FALSE, xbins = bins[c("start", "end", "size")], name = "Campaigns",
        marker = list(color = "#C65378", line = list(color = "rgba(255,255,255,0.35)", width = 0.5)),
        hovertemplate = "%{y:,} campaigns<extra></extra>"
      ) %>%
      add_trace(
        x = rep(tr(med), length(ys)), y = ys, yaxis = "y2", type = "scatter", mode = "lines",
        name = "Median", line = list(color = "#E8A33D", width = 2.5),
        text = rep(med_txt, length(ys)), hovertemplate = "%{text}<extra></extra>"
      ) %>%
      add_trace(
        x = rep(tr(mu), length(ys)), y = ys, yaxis = "y2", type = "scatter", mode = "lines",
        name = "Mean", line = list(color = "#4FA3A5", width = 2.5, dash = "dash"),
        text = rep(mu_txt, length(ys)), hovertemplate = "%{text}<extra></extra>"
      ) %>%
      nyk_plot(
        bargap = 0.04,
        hovermode = "closest",
        margin = list(l = 55, r = 15, t = 10, b = 50),
        xaxis = xaxis,
        yaxis = list(title = "Campaigns", gridcolor = "#F0E8EC", rangemode = if (isTRUE(input$p2_log_y)) "normal" else "tozero",
                     type = if (isTRUE(input$p2_log_y)) "log" else "linear"),
        yaxis2 = list(overlaying = "y", range = c(0, 1), visible = FALSE),
        legend = list(orientation = "h", x = 0, y = 1.12)
      )
  })
  
  output$p2_dist_warn <- renderUI({
    notes <- list()
    if (isTRUE(input$p2_log_x) && !p2_use_log()) {
      notes <- append(notes, list(p(class = "panel-note", "Logarithmic X-axis is unavailable because this variable contains zero or negative values. Switch the X-axis back to Linear.")))
    }
    if (isTRUE(input$p2_log_y)) {
      notes <- append(notes, list(p(class = "panel-note", "A logarithmic Y-axis helps compare bins with very different campaign counts. Bins with zero campaigns cannot be displayed on a logarithmic axis.")))
    }
    if (length(notes)) do.call(tagList, notes)
  })
  
  output$p2_dist_note <- renderUI({
    sh   <- p2_shape(p2_x())
    bins <- p2_bins()
    msg <- switch(sh$label,
                  "close to uniform" = "Campaign values are spread fairly evenly across the range, with no strong concentration around one value.",
                  "roughly symmetric" = "Most campaigns cluster around the middle, with similar spread on both sides. The mean and median are relatively close.",
                  "moderately right-skewed" = "Most campaigns have lower values, while a smaller number of higher-value campaigns pull the mean above the median.",
                  "strongly right-skewed" = "Most campaigns have relatively low values, while a few very high values create a long right tail and pull the mean upward.",
                  "left-skewed" = "Most campaigns have higher values, while a smaller number of low-value campaigns create a longer left tail and pull the mean downward.",
                  ""
    )
    shown <- if (bins$whole) {
      sprintf("%d bins selected; this variable takes whole numbers, so the chart shows %d bars, %s.", bins$n, bins$bars,
              if (bins$size == 1) "one for each value" else sprintf("each covering up to %d values", bins$size))
    } else {
      sprintf("%d bins selected.", bins$n)
    }
    tagList(
      p(class = "panel-note", msg),
      p(class = "panel-note", paste(shown, "More bins show finer detail in the distribution, while fewer bins provide a broader overview. The selected bin count changes the visual detail, not the underlying data."))
    )
  })
  
  # ============================ Section C ============================
  p2_cmp <- reactive({
    req(input$p2_cmp_group, input$p2_cmp_measure)
    p2_group_stats(input$p2_cmp_group, input$p2_cmp_measure)
  })
  
  output$p2_cmp_sub <- renderText({
    req(input$p2_cmp_measure)
    basis <- if (is.null(P2_MEASURES[[input$p2_cmp_measure]]$num)) "median" else "pooled rate"
    sprintf("Each dot shows the group's estimated value (%s); bars show 95%% bootstrap confidence intervals; dashed line shows the overall value.", basis)
  })
  
  output$p2_cmp_plot <- renderPlotly({
    r    <- p2_cmp()
    st   <- r$stats[order(-r$stats$Estimate), ]
    kind <- r$meta$kind
    
    rng <- range(c(st$Lo, st$Hi, r$overall))
    pad <- if (diff(rng) > 0) diff(rng) * 0.7 else abs(r$overall) * 0.05
    
    est_txt <- vapply(st$Estimate, function(z) p2_fmt(z, kind), character(1))
    lo_txt  <- vapply(st$Lo, function(z) p2_fmt(z, kind), character(1))
    hi_txt  <- vapply(st$Hi, function(z) p2_fmt(z, kind), character(1))
    hover <- sprintf("<b>%s</b><br>%s<br>95%% interval: %s to %s<br>%s campaigns",
                     st$Group, est_txt, lo_txt, hi_txt, fmt_int(st$n))
    
    plot_ly(
      st, x = ~Group, y = ~Estimate, type = "scatter", mode = "markers",
      marker = list(color = "#C65378", size = 12, line = list(color = "#FFFFFF", width = 1.5)),
      error_y = list(type = "data", symmetric = FALSE,
                     array = st$Hi - st$Estimate, arrayminus = st$Estimate - st$Lo,
                     color = "#C65378", thickness = 2.5, width = 8),
      hoverinfo = "text", hovertext = hover
    ) %>%
      nyk_plot(
        margin = list(l = 70, r = 20, t = 10, b = 55),
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = r$overall, y1 = r$overall,
                           line = list(color = "#8C828A", dash = "dash", width = 1.2))),
        annotations = list(list(xref = "paper", x = 1, y = r$overall, xanchor = "right", yanchor = "bottom",
                                showarrow = FALSE, text = paste("Overall", p2_fmt(r$overall, kind)),
                                font = list(size = 10))),
        xaxis = list(title = "", categoryorder = "array", categoryarray = st$Group, showgrid = FALSE),
        yaxis = list(title = r$meta$label, range = c(rng[1] - pad, rng[2] + pad), gridcolor = "#F0E8EC")
      )
  })
  
  output$p2_cmp_note <- renderUI({
    r    <- p2_cmp()
    st   <- r$stats
    kind <- r$meta$kind
    grp_lab <- tolower(names(P2_GROUPS)[match(input$p2_cmp_group, P2_GROUPS)])
    hi <- st[which.max(st$Estimate), ]
    lo <- st[which.min(st$Estimate), ]
    spread <- hi$Estimate - lo$Estimate
    spread_txt <- if (kind == "pct") {
      sprintf("%.2f percentage points", spread)
    } else {
      paste(p2_fmt(spread, kind), tolower(r$meta$col))
    }
    
    overlap <- hi$Lo <= lo$Hi
    ci_txt <- if (overlap) {
      "Their 95% bootstrap confidence intervals overlap, so the estimates show no clear visual separation. The observed differences are small relative to the uncertainty in the estimates."
    } else {
      "Their 95% bootstrap confidence intervals do not overlap."
    }
    msg <- sprintf("Across %s, the highest estimate is for '%s' and the lowest for '%s', with a difference of %s. %s",
                   grp_lab, hi$Group, lo$Group, spread_txt, ci_txt)
    p(class = "panel-note", msg)
  })
}

# ==============================================================================
# PAGE 3 : STRATEGIC PROFITABILITY   (drop-in block)
#
# Needs (defined earlier in the combined file):
#   page 1 : camp, CHANNELS, fmt_int(), fmt_inr(), fmt_compact(), nyk_plot(), panel_card()
#   page 2 : PAGE2_CSS (the .ctrl-row, .stat-badge and .dl-row styles are reused)
#
# Contents:
#   - page3_ui()     : the tab pane for page 3 (replaces the placeholder panel)
#   - page3_server() : all outputs for page 3 (call inside server())
# ==============================================================================

# ------------------------------------------------------------------------------
# P3.1  Data: unit economics per campaign
#   Spend = Acquisition_Cost x Conversions   (CPA = Acquisition_Cost)
#   AOV   = Revenue per conversion
#   ROI   = (Revenue - Spend) / Spend = AOV / CPA - 1      (exact identity)
# ------------------------------------------------------------------------------
camp3 <- camp %>%
  mutate(
    Spend = Campaign_Spend,
    CPA   = Acquisition_Cost,
    AOV   = Revenue / Conversions,
    Duration_Band = cut(
      Duration, breaks = c(0, 10, 15, 20, 25, Inf),
      labels = c("5-10 days", "11-15 days", "16-20 days", "21-25 days", "26-30 days")
    )
  )

P3_N <- nrow(camp3)

# Axis limits for the unit-economics map, for both the log view (6% padding in log space)
# and the linear view (4% padding, never below zero)
P3_AX <- local({
  pad_log <- function(v) 10^(log10(range(v)) + c(-0.06, 0.06))
  pad_lin <- function(v) {
    r <- range(v)
    c(max(0, r[1] - 0.04 * diff(r)), r[2] + 0.04 * diff(r))
  }
  list(
    log = list(x = pad_log(camp3$CPA), y = pad_log(camp3$AOV), line = pad_log(c(camp3$CPA, camp3$AOV))),
    lin = list(x = pad_lin(camp3$CPA), y = pad_lin(camp3$AOV), line = pad_lin(c(camp3$CPA, camp3$AOV)))
  )
})

# ------------------------------------------------------------------------------
# P3.2  Definitions
# ------------------------------------------------------------------------------

# Pooled (ratio-of-sums) metrics. R = total revenue, S = total spend, C = total conversions.
P3_METRICS <- list(
  ROI = list(label = "ROI (\u00D7)",               kind = "ratio", col = "Campaign_ROI",
             stat = function(R, S, C) (R - S) / S),
  CPA = list(label = "Cost per conversion (CPA, \u20B9)",      kind = "inr1",  col = "CPA",
             stat = function(R, S, C) S / C),
  AOV = list(label = "Revenue per conversion (\u20B9)",  kind = "inr1",  col = "AOV",
             stat = function(R, S, C) R / C)
)
P3_METRIC_CHOICES <- setNames(names(P3_METRICS), vapply(P3_METRICS, function(m) m$label, character(1)))

P3_GROUPS <- c(
  "Campaign Type"         = "Campaign_Type",
  "Target Audience"       = "Target_Audience",
  "Customer Segment"      = "Customer_Segment",
  "Language"              = "Language",
  "Channels per campaign" = "Channels_Label",
  "Campaign duration"     = "Duration_Band"
)

P3_CACHE <- new.env(parent = emptyenv())

# ------------------------------------------------------------------------------
# P3.3  Helpers
# ------------------------------------------------------------------------------
p3_fmt <- function(x, kind) {
  switch(kind,
         ratio = sprintf("%.2f\u00D7", x),
         inr1  = paste0("\u20B9", format(round(x, 1), nsmall = 1, big.mark = ",", trim = TRUE)),
         as.character(round(x, 2))
  )
}

p3_fmt_diff <- function(x, kind) {
  if (kind == "ratio") sprintf("%+.2f\u00D7", x) else sprintf("%+.1f", x)
}

# Full-dataset share of spend and revenue from loss-making campaigns (computed once)
P3_ST <- local({
  loss <- camp3$AOV < camp3$CPA
  list(
    loss_spend = sum(camp3$Spend[loss]) / sum(camp3$Spend) * 100,
    loss_rev   = sum(camp3$Revenue[loss]) / sum(camp3$Revenue) * 100
  )
})

# Campaigns shown on the scatter (the summary figures always use every campaign)
P3_MAP_N <- min(5000, P3_N)

# A fresh random sample, drawn without replacement
p3_map_sample <- function() {
  set.seed(NULL)   # the bootstrap code sets fixed seeds, so re-randomise before sampling
  camp3[sample.int(P3_N, P3_MAP_N, replace = FALSE), ] %>%
    mutate(
      Status = ifelse(AOV < CPA, "Loss-making", "Profitable"),
      Hover  = sprintf("<b>%s</b><br>CPA: \u20B9%s<br>Revenue per conversion: \u20B9%s<br>ROI: %.2f\u00D7",
                       Campaign_ID, fmt_int(CPA), fmt_int(AOV), Campaign_ROI)
    )
}

# Pooled metric per group with 95% bootstrap intervals
p3_group_stats <- function(grp, meas, B = 400L) {
  key <- paste("grp", grp, meas, sep = "|")
  if (exists(key, envir = P3_CACHE, inherits = FALSE)) {
    return(get(key, envir = P3_CACHE, inherits = FALSE))
  }
  m      <- P3_METRICS[[meas]]
  d      <- camp3[!is.na(camp3[[grp]]), ]
  g      <- as.character(d[[grp]])
  idx_by <- split(seq_len(nrow(d)), g)
  
  set.seed(5)
  rows <- lapply(names(idx_by), function(nm) {
    ii <- idx_by[[nm]]
    n  <- length(ii)
    R <- d$Revenue[ii]; S <- d$Spend[ii]; C <- d$Conversions[ii]
    est <- m$stat(sum(R), sum(S), sum(C))
    bs  <- replicate(B, {
      s <- sample.int(n, n, replace = TRUE)
      m$stat(sum(R[s]), sum(S[s]), sum(C[s]))
    })
    data.frame(Group = nm, n = n, Estimate = est,
               Lo = unname(quantile(bs, 0.025)), Hi = unname(quantile(bs, 0.975)),
               stringsAsFactors = FALSE)
  })
  stats <- do.call(rbind, rows)
  
  overall <- m$stat(sum(d$Revenue), sum(d$Spend), sum(d$Conversions))
  res <- list(stats = stats, overall = overall, meta = m, order = levels(droplevels(factor(d[[grp]]))))
  assign(key, res, envir = P3_CACHE)
  res
}

# With-vs-without comparison for each channel (pooled metric, bootstrap CI of the difference)
p3_channel_stats <- function(meas, B = 200L) {
  key <- paste("chan", meas, sep = "|")
  if (exists(key, envir = P3_CACHE, inherits = FALSE)) {
    return(get(key, envir = P3_CACHE, inherits = FALSE))
  }
  stat <- P3_METRICS[[meas]]$stat
  N  <- nrow(camp3)
  R  <- camp3$Revenue; S <- camp3$Spend; C <- camp3$Conversions
  FL <- as.matrix(camp3[paste0("ch_", CHANNELS)]) * 1
  
  split_stat <- function(r, s, cv, fl) {
    Rw <- colSums(fl * r); Sw <- colSums(fl * s); Cw <- colSums(fl * cv)
    list(w = stat(Rw, Sw, Cw), wo = stat(sum(r) - Rw, sum(s) - Sw, sum(cv) - Cw))
  }
  
  est <- split_stat(R, S, C, FL)
  set.seed(11)
  diffs <- matrix(NA_real_, nrow = B, ncol = length(CHANNELS))
  for (b in seq_len(B)) {
    ix <- sample.int(N, N, replace = TRUE)
    bs <- split_stat(R[ix], S[ix], C[ix], FL[ix, , drop = FALSE])
    diffs[b, ] <- bs$w - bs$wo
  }
  
  out <- data.frame(
    Channel = CHANNELS, With = unname(est$w), Without = unname(est$wo), Diff = unname(est$w - est$wo),
    Lo = unname(apply(diffs, 2, quantile, probs = 0.025)), Hi = unname(apply(diffs, 2, quantile, probs = 0.975)),
    n_with = unname(colSums(FL)), n_without = unname(N - colSums(FL)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  out$Significant <- out$Lo > 0 | out$Hi < 0
  assign(key, out, envir = P3_CACHE)
  out
}


# ------------------------------------------------------------------------------
# P3.4  User interface
# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# P3.5  Server logic
# ------------------------------------------------------------------------------
page3_server <- function(input, output, session) {
  
  # ============================ Unit economics map ============================
  # Keep the initial sample so Reset All can restore it; the resample button draws a new one.
  p3_initial_sample <- p3_map_sample()
  p3_sample <- reactiveVal(p3_initial_sample)
  observeEvent(input$p3_resample, {
    p3_sample(p3_map_sample())
  }, ignoreInit = TRUE)
  observeEvent(input$reset_all, {
    p3_sample(p3_initial_sample)
  }, ignoreInit = TRUE)
  
  output$p3_map_plot <- renderPlotly({
    use_log   <- isTRUE(input$p3_map_log)
    ax        <- if (use_log) P3_AX$log else P3_AX$lin
    rg        <- function(r) if (use_log) log10(r) else r
    scale_txt <- if (use_log) ", log scale" else ""
    
    plot_ly(
      p3_sample(), x = ~CPA, y = ~AOV, color = ~Status,
      colors = c("Profitable" = "#C65378", "Loss-making" = "#E8A33D"),
      type = "scattergl", mode = "markers",
      marker = list(size = 4, opacity = 0.35),
      text = ~Hover, hoverinfo = "text"
    ) %>%
      add_trace(
        x = ax$line, y = ax$line, type = "scatter", mode = "lines",
        name = "Break-even (revenue = cost)", inherit = FALSE,
        line = list(color = "#8C828A", dash = "dash", width = 1.6), hoverinfo = "skip"
      ) %>%
      nyk_plot(
        margin = list(l = 60, r = 15, t = 10, b = 70),
        xaxis = list(title = paste0("Cost per conversion (CPA, \u20B9", scale_txt, ")"),
                     type = if (use_log) "log" else "linear",
                     range = rg(ax$x), tickprefix = "\u20B9", tickformat = ",.0f", gridcolor = "#F0E8EC"),
        yaxis = list(title = paste0("Revenue per conversion (\u20B9", scale_txt, ")"),
                     type = if (use_log) "log" else "linear",
                     range = rg(ax$y), tickprefix = "\u20B9", tickformat = ",.0f", gridcolor = "#F0E8EC"),
        legend = list(orientation = "h", x = 0, y = -0.28)
      )
  })
  
  output$p3_map_note <- renderUI({
    p(
      class = "panel-note",
      sprintf("Campaigns above the dashed line are profitable, while those below it are loss-making. The map highlights campaigns that fail to recover their acquisition costs. Across the full dataset, these loss-making campaigns consume %.1f%% of total spend but generate only %.1f%% of total revenue, indicating that they account for a substantial share of spending while contributing relatively little revenue. (* the summary figures are calculated using all %s campaigns).",
              P3_ST$loss_spend, P3_ST$loss_rev, fmt_int(P3_N))
    )
  })
  
  # ============================ Group comparison ============================
  p3_grp <- reactive({
    req(input$p3_grp_var, input$p3_grp_metric)
    p3_group_stats(input$p3_grp_var, input$p3_grp_metric)
  })
  
  output$p3_grp_plot <- renderPlotly({
    r    <- p3_grp()
    kind <- r$meta$kind
    st   <- r$stats
    st   <- if (identical(input$p3_grp_var, "Duration_Band")) st[match(r$order, st$Group), ] else st[order(-st$Estimate), ]
    
    rng <- range(c(st$Lo, st$Hi, r$overall))
    pad <- if (diff(rng) > 0) diff(rng) * 0.7 else abs(r$overall) * 0.05
    
    f <- function(z) vapply(z, function(v) p3_fmt(v, kind), character(1))
    hover <- sprintf("<b>%s</b><br>%s<br>95%% interval: %s to %s<br>%s campaigns",
                     st$Group, f(st$Estimate), f(st$Lo), f(st$Hi), fmt_int(st$n))
    
    plot_ly(
      st, x = ~Group, y = ~Estimate, type = "scatter", mode = "markers",
      marker = list(color = "#C65378", size = 12, line = list(color = "#FFFFFF", width = 1.5)),
      error_y = list(type = "data", symmetric = FALSE,
                     array = st$Hi - st$Estimate, arrayminus = st$Estimate - st$Lo,
                     color = "#C65378", thickness = 2.5, width = 8),
      hoverinfo = "text", hovertext = hover
    ) %>%
      nyk_plot(
        margin = list(l = 70, r = 20, t = 10, b = 55),
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = r$overall, y1 = r$overall,
                           line = list(color = "#8C828A", dash = "dash", width = 1.2))),
        annotations = list(list(xref = "paper", x = 1, y = r$overall, xanchor = "right", yanchor = "bottom",
                                showarrow = FALSE, text = paste("Overall", p3_fmt(r$overall, kind)), font = list(size = 10))),
        xaxis = list(title = "", categoryorder = "array", categoryarray = st$Group, showgrid = FALSE),
        yaxis = list(title = r$meta$label, range = c(rng[1] - pad, rng[2] + pad), gridcolor = "#F0E8EC")
      )
  })
  
  output$p3_grp_note <- renderUI({
    r    <- p3_grp()
    st   <- r$stats
    kind <- r$meta$kind
    grp_lab <- tolower(names(P3_GROUPS)[match(input$p3_grp_var, P3_GROUPS)])
    hi <- st[which.max(st$Estimate), ]
    lo <- st[which.min(st$Estimate), ]
    spread <- hi$Estimate - lo$Estimate
    spread_txt <- if (kind == "ratio") sprintf("%.2f\u00D7", spread) else paste0("\u20B9", format(round(spread, 1), nsmall = 1))
    
    overlap <- hi$Lo <= lo$Hi
    metric_txt <- c(ROI = "ROI", CPA = "cost per conversion (CPA)", AOV = "revenue per conversion")[[input$p3_grp_metric]]
    ci_txt <- if (overlap) {
      "Their 95% bootstrap confidence intervals overlap, indicating no clear visual separation between these estimates. The observed differences are small relative to the uncertainty in the estimates."
    } else {
      "Their 95% bootstrap confidence intervals do not overlap."
    }
    msg <- sprintf("Across %s, the estimated %s differs by %s between the highest ('%s') and lowest ('%s') groups. %s",
                   grp_lab, metric_txt, spread_txt, hi$Group, lo$Group, ci_txt)
    p(class = "panel-note", msg)
  })
  
  # ============================ Channels ============================
  p3_chan <- reactive({
    req(input$p3_chan_metric)
    p3_channel_stats(input$p3_chan_metric)
  })
  
  output$p3_chan_bars <- renderPlotly({
    d    <- p3_chan()
    m    <- P3_METRICS[[input$p3_chan_metric]]
    kind <- m$kind
    f    <- function(z) vapply(z, function(v) p3_fmt(v, kind), character(1))
    
    plot_ly(d, x = ~Channel) %>%
      add_bars(y = ~With, name = "With channel", marker = list(color = "#C65378"),
               text = f(d$With), textposition = "outside", textfont = list(size = 9), cliponaxis = FALSE,
               hoverinfo = "text", hovertext = sprintf("<b>%s</b><br>With: %s (%s campaigns)", d$Channel, f(d$With), fmt_int(d$n_with))) %>%
      add_bars(y = ~Without, name = "Without channel", marker = list(color = "#B8B8C0"),
               text = f(d$Without), textposition = "outside", textfont = list(size = 9), cliponaxis = FALSE,
               hoverinfo = "text", hovertext = sprintf("<b>%s</b><br>Without: %s (%s campaigns)", d$Channel, f(d$Without), fmt_int(d$n_without))) %>%
      nyk_plot(
        barmode = "group", bargap = 0.25,
        margin = list(l = 60, r = 10, t = 25, b = 45),
        xaxis = list(title = "", showgrid = FALSE),
        yaxis = list(title = m$label, rangemode = "tozero", gridcolor = "#F0E8EC",
                     range = c(0, max(c(d$With, d$Without)) * 1.18)),
        legend = list(orientation = "h", x = 0, y = 1.14)
      )
  })
  
  output$p3_chan_diff <- renderPlotly({
    d    <- p3_chan()
    m    <- P3_METRICS[[input$p3_chan_metric]]
    kind <- m$kind
    lim  <- max(abs(c(d$Lo, d$Hi))) * 1.4
    hover <- sprintf("<b>%s</b><br>With minus without: %s<br>95%% interval: %s to %s",
                     d$Channel, p3_fmt_diff(d$Diff, kind), p3_fmt_diff(d$Lo, kind), p3_fmt_diff(d$Hi, kind))
    
    plot_ly(
      d, x = ~Channel, y = ~Diff, type = "scatter", mode = "markers",
      marker = list(color = ifelse(d$Significant, "#C65378", "#7B5A80"), size = 11, line = list(color = "#FFFFFF", width = 1.5)),
      error_y = list(type = "data", symmetric = FALSE, array = d$Hi - d$Diff, arrayminus = d$Diff - d$Lo,
                     color = "#7B5A80", thickness = 2.2, width = 8),
      hoverinfo = "text", hovertext = hover
    ) %>%
      nyk_plot(
        margin = list(l = 65, r = 10, t = 25, b = 45),
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
                           line = list(color = "#8C828A", dash = "dash", width = 1.4))),
        xaxis = list(title = "", showgrid = FALSE),
        yaxis = list(title = paste("With minus without:", if (kind == "ratio") "ROI (\u00D7)" else "\u20B9"),
                     range = c(-lim, lim), gridcolor = "#F0E8EC", zeroline = FALSE)
      )
  })
  
  output$p3_chan_note <- renderUI({
    d <- p3_chan()
    metric_txt <- c(ROI = "ROI", CPA = "cost per conversion (CPA)", AOV = "revenue per conversion")[[input$p3_chan_metric]]
    excl <- d[d$Significant, ]   # channels whose interval does not include zero
    msg <- if (nrow(excl) == 0) {
      sprintf("The estimated %s is broadly similar for campaigns using and not using each channel. The 95%% bootstrap confidence intervals for all six channel differences include zero, meaning that zero difference remains plausible given the observed data. The direction and magnitude of the differences therefore remain uncertain.",
              metric_txt)
    } else {
      found <- paste(sprintf("%s (%s with the channel)", excl$Channel, ifelse(excl$Diff > 0, "higher", "lower")), collapse = ", ")
      rest <- if (nrow(excl) < nrow(d)) {
        " For the other channels, the intervals include zero, so zero difference remains plausible and the direction of the difference is uncertain."
      } else {
        ""
      }
      sprintf("The left chart compares the estimated %s with and without each channel; the right chart shows the difference. The 95%% bootstrap confidence intervals do not include zero for: %s.%s With six channels compared, treat this as a lead to verify.",
              metric_txt, found, rest)
    }
    p(class = "panel-note", msg)
  })
  
  
}

# ==============================================================================
# PAGE 4 : FUNNEL DIAGNOSTICS   (drop-in block)
#
# Needs (defined earlier in the combined file):
#   page 1 : camp, MONTHLY, CHANNELS, fmt_int(), nyk_plot(), panel_card()
#   page 2 : PAGE2_CSS  (.step-chip, .stat-badge, .dl-row, .ctrl-row styles are reused)
#   page 3 : camp3      (adds Duration_Band)
#
# Main message of the page:
#   1) which funnel stage separates strong campaigns from weak ones
#   2) whether the funnel is stable over time
#   3) how language x customer segment combinations compare
#
# Contents:
#   - page4_ui()     : the tab pane for page 4 (replaces the placeholder panel)
#   - page4_server() : all outputs for page 4 (call inside server())
# ==============================================================================

P4_CACHE <- new.env(parent = emptyenv())   # heavy results are computed on first visit, then cached

# ------------------------------------------------------------------------------
# P4.2  Strong vs weak campaigns, monthly stability
# ------------------------------------------------------------------------------
P4_RATES <- camp3 %>%
  mutate(Yield_r = ifelse(Impressions > 0, Conversions / Impressions, NA_real_))

# Pooled stage rates for the weakest and strongest quarter of campaigns (by overall yield)
P4_QUART <- P4_RATES %>%
  filter(is.finite(Yield_r)) %>%
  mutate(Q = ntile(Yield_r, 4)) %>%
  filter(Q %in% c(1, 4)) %>%
  group_by(Q) %>%
  summarise(Imp = sum(Impressions), Clk = sum(Clicks), Led = sum(Leads), Cnv = sum(Conversions), .groups = "drop") %>%
  mutate(CTR = Clk / Imp * 100, LR = Led / Clk * 100, CR = Cnv / Led * 100)

P4_MONTH <- camp3 %>%
  filter(!is.na(Launch_Date)) %>%
  mutate(Month = floor_date(Launch_Date, "month")) %>%
  group_by(Month) %>%
  summarise(Imp = sum(Impressions), Clk = sum(Clicks), Led = sum(Leads), Cnv = sum(Conversions), .groups = "drop") %>%
  arrange(Month) %>%
  mutate(
    CTR     = Clk / Imp * 100,
    LR      = Led / Clk * 100,
    CR      = Cnv / Led * 100,
    Partial = Month %in% MONTHLY$Month[MONTHLY$Partial],
    Label   = paste0(format(Month, "%b %Y"), ifelse(Partial, "*", ""))
  )

# ------------------------------------------------------------------------------
# P4.3  Language x customer segment: pooled funnel rate per pairing
#   Pooled rate (total numerator / total denominator) for each language x segment cell.
# ------------------------------------------------------------------------------
P4_STEPS <- list(
  CTR   = list(label = "Click-through rate (CTR)", short = "CTR",             num = "Clicks",      den = "Impressions"),
  LR    = list(label = "Lead rate",                short = "lead rate",       num = "Leads",       den = "Clicks"),
  CR    = list(label = "Conversion rate",          short = "conversion rate", num = "Conversions", den = "Leads"),
  Yield = list(label = "Overall yield",            short = "yield",           num = "Conversions", den = "Impressions")
)
P4_STEP_CHOICES <- setNames(names(P4_STEPS), vapply(P4_STEPS, function(s) s$label, character(1)))

# Categorical variables available on both heatmap axes.
# Raw Channel_Used is intentionally excluded: it has 156 combinations and would
# create an unreadably large heatmap. Channels_Label is a compact alternative.
HEAT_VAR_CHOICES <- c(
  "Campaign Type" = "Campaign_Type",
  "Target Audience" = "Target_Audience",
  "Customer Segment" = "Customer_Segment",
  "Language" = "Language",
  "Channels per campaign" = "Channels_Label"
)

HEAT_METRICS <- list(
  ROI = list(label = "Return on investment (ROI)", kind = "ratio"),
  CPA = list(label = "Cost per acquisition (CPA)", kind = "inr1"),
  CTR = list(label = "Click-through rate (CTR)", kind = "percent", num = "Clicks", den = "Impressions"),
  LR = list(label = "Lead rate", kind = "percent", num = "Leads", den = "Clicks"),
  CR = list(label = "Conversion rate", kind = "percent", num = "Conversions", den = "Leads"),
  Yield = list(label = "Overall yield", kind = "percent", num = "Conversions", den = "Impressions")
)
HEAT_METRIC_CHOICES <- c(
  "ROI" = "ROI", "CPA" = "CPA",
  "CTR" = "CTR", "Lead Rate" = "LR",
  "Conversion Rate" = "CR", "Overall Yield" = "Yield"
)

# Calculate one pooled value for every selected X-by-Y category combination.
# Financial metrics use aggregated revenue/spend/conversions; funnel rates use
# the ratio of summed numerators to summed denominators (never mean campaign rates).
interaction_heat_data <- function(x_var, y_var, metric) {
  if (x_var == y_var) stop("Choose two different categorical variables for the heatmap axes.")
  
  x_levels <- sort(unique(as.character(camp3[[x_var]][!is.na(camp3[[x_var]])])))
  y_levels <- sort(unique(as.character(camp3[[y_var]][!is.na(camp3[[y_var]])])))
  d <- camp3 %>%
    filter(!is.na(.data[[x_var]]), !is.na(.data[[y_var]])) %>%
    group_by(across(all_of(c(x_var, y_var)))) %>%
    summarise(
      Revenue = sum(Revenue, na.rm = TRUE),
      Spend = sum(Spend, na.rm = TRUE),
      Conversions = sum(Conversions, na.rm = TRUE),
      Impressions = sum(Impressions, na.rm = TRUE),
      Clicks = sum(Clicks, na.rm = TRUE),
      Leads = sum(Leads, na.rm = TRUE),
      Campaigns = n(),
      .groups = "drop"
    )
  
  if (metric == "ROI") {
    d$Value <- ifelse(d$Spend > 0, (d$Revenue - d$Spend) / d$Spend, NA_real_)
    overall_spend <- sum(camp3$Spend, na.rm = TRUE)
    overall <- if (overall_spend > 0) (sum(camp3$Revenue, na.rm = TRUE) - overall_spend) / overall_spend else NA_real_
  } else if (metric == "CPA") {
    d$Value <- ifelse(d$Conversions > 0, d$Spend / d$Conversions, NA_real_)
    overall_conv <- sum(camp3$Conversions, na.rm = TRUE)
    overall <- if (overall_conv > 0) sum(camp3$Spend, na.rm = TRUE) / overall_conv else NA_real_
  } else {
    st <- HEAT_METRICS[[metric]]
    den <- d[[st$den]]
    d$Value <- ifelse(den > 0, d[[st$num]] / den * 100, NA_real_)
    overall_den <- sum(camp3[[st$den]], na.rm = TRUE)
    overall <- if (overall_den > 0) sum(camp3[[st$num]], na.rm = TRUE) / overall_den * 100 else NA_real_
  }
  
  val <- matrix(NA_real_, nrow = length(x_levels), ncol = length(y_levels),
                dimnames = list(x_levels, y_levels))
  cnt <- matrix(0, nrow = length(x_levels), ncol = length(y_levels),
                dimnames = list(x_levels, y_levels))
  if (nrow(d)) {
    for (i in seq_len(nrow(d))) {
      xi <- as.character(d[[x_var]][i]); yi <- as.character(d[[y_var]][i])
      val[xi, yi] <- d$Value[i]
      cnt[xi, yi] <- d$Campaigns[i]
    }
  }
  finite <- val[is.finite(val)]
  list(
    val = val, cnt = cnt, overall = overall,
    lo = if (length(finite)) min(finite) else NA_real_,
    hi = if (length(finite)) max(finite) else NA_real_,
    meta = HEAT_METRICS[[metric]], x_var = x_var, y_var = y_var,
    x_label = names(HEAT_VAR_CHOICES)[match(x_var, HEAT_VAR_CHOICES)],
    y_label = names(HEAT_VAR_CHOICES)[match(y_var, HEAT_VAR_CHOICES)],
    metric = metric
  )
}


# ------------------------------------------------------------------------------
# P4.4  User interface
# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# P4.5  Server logic
# ------------------------------------------------------------------------------
page4_server <- function(input, output, session) {
  
  # ============================ Strong vs weak ============================
  output$p4_strong_plot <- renderPlotly({
    q <- P4_QUART
    weak <- q[q$Q == 1, ]; strong <- q[q$Q == 4, ]
    cats <- c("Click-through rate (CTR)", "Lead rate", "Conversion rate")
    vw <- c(weak$CTR, weak$LR, weak$CR)
    vs <- c(strong$CTR, strong$LR, strong$CR)
    
    plot_ly(x = cats) %>%
      add_bars(y = vw, name = "Weakest 25%", marker = list(color = "#B8B8C0"),
               text = sprintf("%.1f%%", vw), textposition = "outside", cliponaxis = FALSE,
               hoverinfo = "text", hovertext = sprintf("<b>%s</b><br>Weakest quarter: %.1f%%", cats, vw)) %>%
      add_bars(y = vs, name = "Strongest 25%", marker = list(color = "#C65378"),
               text = sprintf("%.1f%%", vs), textposition = "outside", cliponaxis = FALSE,
               hoverinfo = "text", hovertext = sprintf("<b>%s</b><br>Strongest quarter: %.1f%% (%.1f\u00D7 the weakest)", cats, vs, vs / vw)) %>%
      nyk_plot(
        barmode = "group", bargap = 0.3,
        margin = list(l = 55, r = 10, t = 25, b = 45),
        xaxis = list(title = "", showgrid = FALSE),
        yaxis = list(title = "Pooled rate (%)", gridcolor = "#F0E8EC", range = c(0, max(c(vs, vw)) * 1.2)),
        legend = list(orientation = "h", x = 0, y = 1.14)
      )
  })
  
  output$p4_strong_note <- renderUI({
    weak   <- P4_QUART[P4_QUART$Q == 1, ]
    strong <- P4_QUART[P4_QUART$Q == 4, ]
    ratio  <- c(CTR = strong$CTR / weak$CTR, LR = strong$LR / weak$LR, CR = strong$CR / weak$CR)
    
    lead_txt <- if (all(ratio > 1)) {
      "The strongest campaigns have higher pooled rates across all three funnel stages."
    } else {
      "The strongest campaigns do not have higher pooled rates at every funnel stage."
    }
    top_stage <- c(CTR = "click-through", LR = "lead", CR = "conversion")[[names(which.max(ratio))]]
    
    tagList(
      p(
        class = "panel-note",
        sprintf("%s Their CTR is approximately %.1f\u00D7 that of the weakest campaigns, compared with %.1f\u00D7 for lead rate and %.1f\u00D7 for conversion rate. The largest relative difference is observed at the %s stage.",
                lead_txt, ratio[["CTR"]], ratio[["LR"]], ratio[["CR"]], top_stage)
      ),
      p(
        class = "panel-note",
        "This comparison highlights how funnel-stage performance differs between high- and low-yield campaigns. Further analysis of audience, language, channel and campaign characteristics can help identify factors associated with these differences."
      )
    )
  })
  
  # ============================ Stability over time ============================
  output$p4_month_plot <- renderPlotly({
    m <- P4_MONTH
    sym <- ifelse(m$Partial, "circle-open", "circle")
    line_trace <- function(p, y, name, color) {
      add_trace(p, x = m$Label, y = y, type = "scatter", mode = "lines+markers", name = name,
                line = list(color = color, width = 2.4),
                marker = list(color = color, size = 7, symbol = sym),
                hovertemplate = paste0("%{y:.2f}%<extra>", name, "</extra>"))
    }
    plot_ly() %>%
      line_trace(m$CTR, "Click-through rate (CTR)", "#C65378") %>%
      line_trace(m$LR,  "Lead rate",          "#7B5A80") %>%
      line_trace(m$CR,  "Conversion rate",    "#E8A33D") %>%
      nyk_plot(
        margin = list(l = 55, r = 10, t = 10, b = 70),
        xaxis = list(title = "", categoryorder = "array", categoryarray = m$Label, tickangle = -35, showgrid = FALSE),
        yaxis = list(title = "Pooled rate (%)", range = c(0, max(c(m$CTR, m$LR, m$CR)) * 1.2), gridcolor = "#F0E8EC"),
        legend = list(orientation = "h", x = 0, y = 1.14)
      )
  })
  
  output$p4_month_note <- renderUI({
    m  <- P4_MONTH[!P4_MONTH$Partial, ]
    rg <- function(x) sprintf("%.1f\u2013%.1f%%", min(x), max(x))
    partial_txt <- if (any(P4_MONTH$Partial)) " The partial last month should be read as incomplete." else ""
    p(
      class = "panel-note",
      sprintf("Across complete months the click-through rate (CTR) stays within %s, the lead rate within %s and the conversion rate within %s.%s",
              rg(m$CTR), rg(m$LR), rg(m$CR), partial_txt)
    )
  })
  
  # ====================== Audience & campaign interaction heatmap ======================
  inter_heat <- reactive({
    req(input$heat_x, input$heat_y, input$heat_metric)
    validate(need(input$heat_x != input$heat_y,
                  "Choose two different categorical variables for the X and Y axes."))
    interaction_heat_data(input$heat_x, input$heat_y, input$heat_metric)
  })
  
  output$inter_heat_caption <- renderUI({
    h <- inter_heat()
    metric_label <- h$meta$label
    p(sprintf(
      "Each cell shows the pooled %s for campaigns in the selected %s and %s categories.",
      metric_label, h$x_label, h$y_label
    ), class = "panel-sub")
  })
  
  output$inter_heat_plot <- renderPlotly({
    h <- inter_heat()
    rows <- rownames(h$val); cols <- colnames(h$val)
    kind <- h$meta$kind
    fmt_value <- function(z) {
      if (kind == "ratio") sprintf("%.2f×", z)
      else if (kind == "inr1") paste0("₹", format(round(z, 1), big.mark = ",", nsmall = 1))
      else sprintf("%.2f%%", z)
    }
    cell_txt <- matrix(ifelse(is.na(as.vector(h$val)), "", vapply(as.vector(h$val), function(z) if (is.na(z)) "" else fmt_value(z), character(1))),
                       nrow = length(rows), ncol = length(cols))
    hover <- matrix(
      sprintf("<b>%s</b> × <b>%s</b><br>%s: %s<br>%s campaigns",
              rep(rows, times = length(cols)), rep(cols, each = length(rows)),
              h$meta$label, as.vector(cell_txt), fmt_int(as.vector(h$cnt))),
      nrow = length(rows), ncol = length(cols)
    )
    color_fmt <- if (kind == "ratio") list(tickformat = ".2f", ticksuffix = "×")
    else if (kind == "inr1") list(tickprefix = "₹", tickformat = ",.0f")
    else list(tickformat = ".2f", ticksuffix = "%")
    nyk_heatmap(h$val, cell_txt, hover, h$y_label, 125, color_fmt,
                isTRUE(input$inter_heat_nums))
  })
  
  output$inter_heat_note <- renderUI({
    h <- inter_heat()
    if (!is.finite(h$lo) || !is.finite(h$hi)) {
      return(p("There are no valid values to compare for this variable and metric combination.", class = "panel-note"))
    }
    pos_hi <- which(h$val == h$hi, arr.ind = TRUE)[1, ]
    pos_lo <- which(h$val == h$lo, arr.ind = TRUE)[1, ]
    pair <- function(pos) paste(rownames(h$val)[pos[1]], "×", colnames(h$val)[pos[2]])
    fmt_value <- function(z) {
      if (h$meta$kind == "ratio") sprintf("%.2f×", z)
      else if (h$meta$kind == "inr1") paste0("₹", format(round(z, 1), big.mark = ",", nsmall = 1))
      else sprintf("%.2f%%", z)
    }
    overall_txt <- if (is.finite(h$overall)) fmt_value(h$overall) else "not available"
    p(sprintf(
      "Across the selected categories, %s ranges from %s for %s to %s for %s. The portfolio-wide pooled value is %s. These are descriptive comparisons; differences do not by themselves establish that one category caused the outcome.",
      h$meta$label, fmt_value(h$lo), pair(pos_lo), fmt_value(h$hi), pair(pos_hi), overall_txt
    ), class = "panel-note")
  })
  
}

BASE_CSS <- "
      :root {
        --plum: #332536;
        --plum-soft: #4A3A4D;
        --rose: #C65378;
        --rose-pale: #F5E9ED;
        --bg: #FAF8F9;
        --card: #FFFFFF;
        --ink: #302B30;
        --title: #332536;
        --muted: #7A7279;
        --line: #E8DEE3;
      }
      html.dark-mode {
        --bg: #171018;
        --card: #241A27;
        --ink: #F1E8F3;
        --title: #F6EAF8;
        --muted: #A99BAD;
        --line: #3D2F41;
        --rose-pale: #3A2441;
      }
      body { background: var(--bg); color: var(--ink); font-size: 13.5px; }
      

      /* ---------- Shell: fixed sidebar + content column ---------- */
      .app-shell { display: flex; min-height: 100vh; }
      .side-panel {
        width: 270px; flex: 0 0 270px; position: sticky; top: 0; height: 100vh;
        overflow-y: auto; align-self: flex-start; background: var(--plum); color: #F5E9ED;
        padding: 24px 16px; display: flex; flex-direction: column; gap: 20px;
      }
      html.dark-mode .side-panel { background: #1F1522; }
      .main-panel { flex: 1; min-width: 0; padding: 24px 36px 48px 36px; }
      .main-inner { max-width: 1120px; margin: 0 auto; }
      @media (max-width: 991px) {
        .app-shell { flex-direction: column; }
        .side-panel { position: static; width: 100%; flex: none; height: auto; }
        .main-panel { padding: 18px 16px 40px 16px; }
      }

      /* ---------- Top header bar (shown on every page) ---------- */
      .top-bar {
        display: flex; justify-content: space-between; align-items: flex-start; gap: 16px;
        padding-bottom: 14px; margin-bottom: 22px; border-bottom: 1px solid var(--line);
      }
      .top-title {
        font-size: 24px; font-weight: 700; color: var(--title); margin: 0;
        display: flex; align-items: center; gap: 12px; flex-wrap: wrap; line-height: 1.25;
      }
      .brand-badge {
        display: inline-block; background: var(--rose); color: #fff; font-weight: 700;
        letter-spacing: 1.5px; font-size: 12px; padding: 4px 10px; border-radius: 5px;
      }
      .top-sub { color: var(--muted); margin: 4px 0 0 0; font-size: 13px; }
      .theme-toggle-btn {
        flex: 0 0 auto; width: 38px; height: 38px; border-radius: 50%; cursor: pointer;
        display: flex; align-items: center; justify-content: center;
        background: var(--rose-pale); color: var(--title); border: 1px solid var(--line);
      }
      .theme-toggle-btn:hover { border-color: var(--rose); }
      .theme-toggle-btn .icon-sun { display: none; }
      html.dark-mode .theme-toggle-btn .icon-sun { display: block; }
      html.dark-mode .theme-toggle-btn .icon-moon { display: none; }

      /* ---------- Sidebar content ---------- */
      .side-heading {
        font-size: 10.5px; letter-spacing: 1.2px; text-transform: uppercase;
        color: #A894AC; margin: 0 0 8px 2px; font-weight: 600;
      }
      .side-nav { display: flex; flex-direction: column; gap: 4px; }
      .side-link {
        display: flex; align-items: center; gap: 10px; text-align: left; color: #E3D6E6;
        border-radius: 8px; padding: 9px 12px; font-size: 13px; font-weight: 500; border: 0; background: transparent;
      }
      .side-link i, .side-link svg { width: 16px; opacity: .9; }
      .side-link:hover { background: var(--plum-soft); color: #fff; }
      .side-link.active, .nav-pills .side-link.active { background: var(--rose); color: #fff; }
      .side-card {
        background: var(--plum-soft); border-radius: 10px; padding: 12px 14px;
        font-size: 12px; line-height: 1.55; color: #E3D6E6;
      }
      html.dark-mode .side-card { background: #2B1F2F; }
      .side-card p { margin: 0 0 8px 0; }
      .side-card p:last-child { margin-bottom: 0; }
      .side-details summary { cursor: pointer; font-size: 12px; font-weight: 600; color: #fff; }
      .side-details p { margin: 6px 0 0 0; font-size: 11.5px; color: #CDBFD0; }
      .side-foot { margin-top: auto; font-size: 10.5px; color: #A894AC; line-height: 1.5; }

      /* ---------- Page header ---------- */
      .page-head { margin-bottom: 18px; }
      .page-kicker { font-size: 11px; font-weight: 600; letter-spacing: 1.2px; text-transform: uppercase; color: var(--rose); }
      .page-title { font-size: 22px; font-weight: 700; margin: 2px 0 4px 0; color: var(--title); }
      .page-sub { color: var(--muted); margin: 0; font-size: 13px; }
      .chip-row { display: flex; flex-wrap: wrap; gap: 8px; }
      .info-chip {
        background: var(--rose-pale); color: var(--title); font-size: 11.5px; font-weight: 500;
        padding: 4px 11px; border-radius: 999px;
      }

      /* ---------- KPI cards ---------- */
      .kpi-grid { display: grid; grid-template-columns: repeat(5, 1fr); gap: 12px; margin-bottom: 18px; }
      @media (max-width: 1250px) { .kpi-grid { grid-template-columns: repeat(3, 1fr); } }
      @media (max-width: 640px)  { .kpi-grid { grid-template-columns: repeat(2, 1fr); } }
      .kpi-card {
        background: var(--card); border: 1px solid var(--line); border-radius: 12px;
        padding: 13px 14px; box-shadow: 0 1px 2px rgba(51,37,54,.04);
        border-top: 3px solid var(--rose);
      }
      .kpi-top { display: flex; justify-content: space-between; align-items: center; }
      .kpi-label { font-size: 10.5px; font-weight: 600; letter-spacing: .8px; color: var(--muted); text-transform: uppercase; }
      .kpi-icon { color: var(--rose); font-size: 13px; }
      .kpi-value { font-size: 21px; font-weight: 700; color: var(--title); margin: 6px 0 2px 0; white-space: nowrap; }
      .kpi-sub { font-size: 11px; color: var(--muted); line-height: 1.35; }

      /* ---------- Panel cards ---------- */
      .panel-card {
        background: var(--card); border: 1px solid var(--line); border-radius: 12px;
        padding: 16px 18px; margin-bottom: 18px; box-shadow: 0 1px 2px rgba(51,37,54,.04);
      }
      .panel-head { display: flex; justify-content: space-between; align-items: flex-start; gap: 12px; margin-bottom: 8px; }
      .panel-title { font-size: 15px; font-weight: 700; color: var(--title); margin: 0; }
      .panel-sub { font-size: 12px; color: var(--muted); margin: 4px 0 0 0; }
      .panel-note { font-size: 11px; color: var(--muted); margin: 6px 0 0 0; line-height: 1.45; }
      .panel-card .form-group, .panel-card .shiny-input-container { margin-bottom: 0; }
      .placeholder-box { text-align: center; color: var(--muted); padding: 60px 20px; }

      /* ---------- Funnel step chips ---------- */
      .step-strip { display: flex; flex-wrap: wrap; gap: 8px; margin: 4px 0 6px 0; }
      .step-chip {
        display: flex; gap: 8px; align-items: center; background: var(--bg);
        border: 1px solid var(--line); border-radius: 8px; padding: 5px 10px; font-size: 11.5px;
      }
      .step-names { color: var(--muted); }
      .step-rate { font-weight: 700; color: var(--rose); }

      /* ---------- Key observations ---------- */
      .obs-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 12px; }
      @media (max-width: 900px) { .obs-grid { grid-template-columns: 1fr; } }
      .obs-item { display: flex; gap: 12px; background: var(--bg); border-radius: 10px; padding: 12px 14px; }
      .obs-item p { margin: 3px 0 0 0; font-size: 12.5px; line-height: 1.5; color: var(--ink); opacity: .85; }
      .obs-item strong { color: var(--title); }
      .obs-icon {
        flex: 0 0 32px; height: 32px; border-radius: 8px; background: var(--rose-pale);
        color: var(--rose); display: flex; align-items: center; justify-content: center;
      }

      /* ---------- Data quality chips, tables, inputs ---------- */
      .qa-row { display: flex; flex-wrap: wrap; gap: 8px; margin: 10px 0; }
      .qa-chip { font-size: 11.5px; padding: 4px 10px; border-radius: 999px; font-weight: 500; }
      .qa-chip svg, .qa-chip i { margin-right: 5px; }
      .qa-ok { background: #E8F3EA; color: #2E6B3A; }
      .qa-warn { background: #FFF1DD; color: #8A5A12; }
      html.dark-mode .qa-ok { background: #1F3A27; color: #9ED8AB; }
      html.dark-mode .qa-warn { background: #3F2F12; color: #F0C987; }
      .table-wrap { max-height: 260px; overflow: auto; border: 1px solid var(--line); border-radius: 8px; }
      .table-wrap table {
        margin: 0; font-size: 11.5px; white-space: nowrap; color: var(--ink);
        --bs-table-color: var(--ink); --bs-table-bg: transparent; --bs-table-border-color: var(--line);
      }
      .table-wrap td, .table-wrap th { border-color: var(--line); color: var(--ink); }
      .table-wrap th { position: sticky; top: 0; background: var(--rose-pale); color: var(--title); z-index: 1; }
      html.dark-mode .table-wrap table {
        --bs-table-striped-bg: rgba(255,255,255,0.04); --bs-table-hover-bg: rgba(255,255,255,0.07);
        --bs-table-striped-color: var(--ink); --bs-table-hover-color: var(--ink);
      }
      html.dark-mode .selectize-input, html.dark-mode .selectize-dropdown {
        background: var(--card); color: var(--ink); border-color: var(--line);
      }
      html.dark-mode .selectize-input.full { background: var(--card); }
      html.dark-mode .selectize-dropdown .active { background: var(--rose-pale); color: var(--title); }
      .nav-tabs { border-color: var(--line); }
      .nav-tabs .nav-link { font-size: 12.5px; padding: 6px 12px; }
      .nav-tabs .nav-link.active { color: var(--rose); font-weight: 600; background: transparent; }
    "

SHELL_CSS <- "
  body, h1, h2, h3, h4, h5, .main-header .logo { font-family: Inter, sans-serif; }
  .skin-blue .main-header .logo, .skin-blue .main-header .logo:hover,
  .skin-blue .main-header .navbar { background: #332536; color: #fff; }
  .main-header .logo { font-size: 16px; font-weight: 700; }
  .skin-blue .main-header .navbar .sidebar-toggle:hover,
  .skin-blue .main-header .navbar .nav > li > a:hover { background: #C65378; color: #fff; }
  .skin-blue .main-header .navbar .nav > li > a { color: #fff; }
  .theme-li { padding: 6px 10px; }
  .main-header .theme-toggle-btn { color: #332536; background: #F5E9ED; }
  html.dark-mode .main-header .theme-toggle-btn { color: #F6EAF8; background: #3A2441; }
  .theme-toggle-btn .icon-sun { display: none; }
  html.dark-mode .theme-toggle-btn .icon-sun { display: inline; }
  html.dark-mode .theme-toggle-btn .icon-moon { display: none; }
  .skin-blue .main-sidebar { background: #332536; }
  .skin-blue .sidebar-menu > li > a { color: #E3D6E6; }
  .skin-blue .sidebar-menu > li.active > a, .skin-blue .sidebar-menu > li:hover > a {
    background: #4A3A4D; color: #fff; border-left-color: #C65378; }
  .sidebar { color: #E3D6E6; }
  .sidebar .side-built { padding: 14px 15px 10px; font-size: 10.5px; line-height: 1.5; color: #A894AC; }
  .sidebar .shiny-input-container { white-space: normal; }
  .side-group { padding: 6px 15px 0; margin: 8px 0 0; font-weight: 700; color: #fff; }
  .content-wrapper, .right-side { background: var(--bg); color: var(--ink); }
  .nav-tabs-custom, .nav-tabs-custom > .tab-content { background: transparent; box-shadow: none; }
  .nav-tabs-custom > .tab-content { padding: 16px 0 0; }
  .nav-tabs-custom > .nav-tabs { background: var(--card); border: 1px solid var(--line); border-radius: 8px; }
  .nav-tabs-custom > .nav-tabs > li > a, .nav-tabs-custom > .nav-tabs > li > a:hover { color: var(--ink); }
  .nav-tabs-custom > .nav-tabs > li.active { border-top-color: #C65378; }
  .nav-tabs-custom > .nav-tabs > li.active > a {
    background: var(--rose-pale); color: var(--title); border-color: transparent; font-weight: 600; }
  .panel-head { flex-wrap: wrap; }
  .overview-img img { width: 100%; max-width: 480px; height: auto; border-radius: 10px; }
  .overview-img a, .overview-text a { color: var(--rose); text-decoration: underline; }
  .overview-text { font-size: 15px; line-height: 1.75; max-width: 680px; }
  .overview-text p { margin-bottom: 16px; }
  .overview-text p.render-note { margin: 28px 0 0; font-size: 12px; line-height: 1.5; color: var(--muted); }
  .render-note i, .render-note svg, .render-note-label { color: var(--rose); font-weight: 600; }
  .render-note i, .render-note svg { margin-right: 5px; font-size: 12px; }
  .metric-guide-details ul { margin: 7px 0 0; padding-left: 22px; }
  .guide-title { font-size: 13px; color: var(--title); margin: 2px 0 8px; }
  .guide-list { margin: 0; padding-left: 22px; font-size: 11.5px; color: var(--ink); }
  .guide-list li { margin-bottom: 5px; }
  .guide-list li strong { color: var(--title); }
  .metric-guide-details li { margin-bottom: 3px; }

  .metric-guide { padding: 4px 2px 12px; }
  .guide-section-title { color: var(--title); font-size: 17px; font-weight: 700; margin: 24px 0 10px; padding-bottom: 8px; border-bottom: 1px solid var(--line); }
  .guide-section-title:first-child { margin-top: 4px; }
  .metric-row { padding: 12px 2px 14px; border-bottom: 1px solid var(--line); }
  .metric-row:last-child { border-bottom: 0; }
  .metric-row-title { color: var(--title); font-size: 14px; font-weight: 700; margin: 0 0 6px; }
  .metric-formula { color: var(--ink); font-family: 'SFMono-Regular', Consolas, monospace; font-size: 13px; font-weight: 600; margin: 3px 0 5px; }
  .metric-row-description { color: var(--muted); font-size: 12.5px; line-height: 1.55; margin: 0; }
  .overview-product-image { display: block; width: 100%; height: auto; max-height: 430px; object-fit: contain; border-radius: 10px; }
  .metric-guide { max-width: 980px; }
  .metric-guide-heading { margin-top: 2px; }
  .metric-guide-card.side-card, html.dark-mode .metric-guide-card.side-card {
    background: var(--card); color: var(--ink); border: 1px solid var(--line); border-radius: 12px;
    padding: 16px 18px; box-shadow: 0 1px 2px rgba(51,37,54,.04); }
  .metric-guide-details { padding: 2px 0 12px; }
  .metric-guide-details + .metric-guide-details { margin-top: 10px; padding-top: 10px; border-top: 1px solid var(--line); }
  .metric-guide-details summary { display: list-item; cursor: pointer; font-size: 13px; color: var(--title); }
  .metric-guide-details p { margin: 7px 0 0; color: var(--ink); }
  .metric-guide-details p strong { color: var(--title); }
  .overview-image-missing { min-height: 240px; border: 1px dashed var(--line); border-radius: 10px; display: flex; flex-direction: column; align-items: center; justify-content: center; color: var(--muted); padding: 20px; text-align: center; }
  .overview-image-missing i { font-size: 28px; margin-bottom: 8px; }
  .sidebar-reset { padding: 10px 15px 6px; }
  .sidebar-reset .btn { width: 100%; border-radius: 7px; font-weight: 600; }
  .sidebar-control-item { padding: 10px 14px 12px; list-style: none; }
  .sidebar-control-item .form-group { margin-bottom: 12px; }
  .sidebar-control-item .control-label { color: #e9dfe9; font-size: 12px; font-weight: 600; }
  .sidebar-control-item .selectize-input, .sidebar-control-item select { border-radius: 6px; }
  .tab-pane, .panel-card { min-width: 0; }
  .dataTables_wrapper { width: 100%; max-width: 100%; font-size: 12px; }
  .dataTables_wrapper .dataTables_scroll { max-width: 100%; }
  .dataTables_wrapper .dataTables_length, .dataTables_wrapper .dataTables_filter { margin-bottom: 8px; }
  .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { font-size: 12px; }
  .dataTables_wrapper .dataTables_scrollBody { border-bottom: 1px solid var(--line); }
  table.dataTable thead th, table.dataTable tbody td { padding: 6px 10px; white-space: nowrap; }
  table.dataTable thead th { font-size: 12px; }

  .btn-default { background: var(--card); color: var(--ink); border-color: var(--line); }
  @media (max-width: 991px) { .metric-grid > div { width: 100%; } }
  @media (max-width: 767px) { .main-header .logo { font-size: 13px; } }
"

THEME_JS <- "
      // ---- Plotly re-theming for dark / light mode ----
      function nykaaIsDark() { return document.documentElement.classList.contains('dark-mode'); }

      function nykaaThemePlots() {
        if (!window.Plotly) { return; }
        var dark = nykaaIsDark();
        var mode = dark ? 'd' : 'l';
        var fc = dark ? '#E3D6E6' : '#4A4449';
        var grid = dark ? 'rgba(255,255,255,0.10)' : '#F0E8EC';
        document.querySelectorAll('.js-plotly-plot').forEach(function(gd) {
          if (gd.__nykMode === mode || !gd.layout) { return; }
          var upd = { 'font.color': fc };
          ['xaxis', 'yaxis'].forEach(function(a) {
            if (gd.layout[a] && gd.layout[a].gridcolor !== undefined) { upd[a + '.gridcolor'] = grid; }
          });
          Plotly.relayout(gd, upd);
          (gd.data || []).forEach(function(t, i) {
            if (t.type === 'funnel') { Plotly.restyle(gd, { 'outsidetextfont.color': fc }, [i]); }
          });
          gd.__nykMode = mode;
        });
      }

      window.toggleNykaaTheme = function() {
        var dark = document.documentElement.classList.toggle('dark-mode');
        document.documentElement.setAttribute('data-bs-theme', dark ? 'dark' : 'light');
        try { localStorage.setItem('nykaa-theme', dark ? 'dark' : 'light'); } catch (e) {}
        var btn = document.getElementById('theme_toggle_btn');
        if (btn) { btn.title = dark ? 'Switch to light mode' : 'Switch to dark mode'; }
        nykaaThemePlots();
      };

      document.addEventListener('DOMContentLoaded', function() {
        var btn = document.getElementById('theme_toggle_btn');
        if (btn && nykaaIsDark()) { btn.title = 'Switch to light mode'; }
        var pending = null;
        new MutationObserver(function() {
          clearTimeout(pending);
          pending = setTimeout(nykaaThemePlots, 150);
        }).observe(document.body, { childList: true, subtree: true });
      });

      // Scroll to top and let charts resize when switching pages
      $(document).on('shown.bs.tab', function() {
        window.scrollTo(0, 0);
        setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 60);
        setTimeout(function() {
          if ($.fn.dataTable) { $($.fn.dataTable.tables({ visible: true, api: false })).DataTable().columns.adjust(); }
        }, 200);
      });
    
      $(document).on('shiny:value', function(e) { e.target.__nykMode = null; });
"

# ------------------------------------------------------------------------------
# 6. USER INTERFACE
# ------------------------------------------------------------------------------
GITHUB_URL <- "https://github.com/manishaasiyol/Visualisation-dashboard"
KAGGLE_URL <- "https://www.kaggle.com/datasets/ishitabahamnia/nykaa-campaign-data-csv"
FB_URL <- "https://www.facebook.com/100044142710696/posts/the-best-is-yet-tothe-best-is-here-what-nykaa-beauty-best-sellers-is-your-fave-s/1903972413036719/"

ext_link <- function(href, ...) tags$a(href = href, target = "_blank", rel = "noopener noreferrer", ...)
ctrls <- function(...) div(class = "ctrl-row", ...)
side_when <- function(menu, tab_id, tab, ...) {
  conditionalPanel(sprintf("input.sidebar == '%s' && input.%s == '%s'", menu, tab_id, tab), ...)
}
tabs <- function(id, ...) tabBox(id = id, width = 12, ...)

metric_row <- function(title, formula, explanation) {
  div(class = "metric-row",
      h4(title, class = "metric-row-title"),
      div(class = "metric-formula", formula),
      p(explanation, class = "metric-row-description"))
}

# Overview image: looked for in www/ or beside the CSV, then embedded in the page
img_paths <- c("www/nykaa_cosmetics.png", "nykaa_cosmetics.png")
img_path  <- img_paths[file.exists(img_paths)][1]
overview_img <- if (is.na(img_path)) {
  div(class = "panel-card placeholder-box",
      paste("Image not found. Put nykaa_cosmetics.png in this folder:", getwd()))
} else {
  tags$img(src = base64enc::dataURI(file = img_path, mime = "image/png"), alt = "Nykaa cosmetics products")
}

overview_tab <- tabPanel(
  "Project Overview", value = "overview",
  fluidRow(
    column(5, class = "overview-img",
           overview_img,
           p(ext_link(FB_URL, "Image source: Nykaa Cosmetics (Facebook)"), class = "panel-note")),
    column(7, class = "overview-text",
           p("This project investigates digital marketing campaign performance using campaign-level e-commerce data associated with Nykaa. It explores how campaign characteristics such as target audience, customer segment, marketing channel and creative language relate to customer engagement, conversions and financial returns."),
           p("The dashboard examines campaign profitability and acquisition costs, identifies drop-offs in the customer conversion funnel, and compares performance across different campaign combinations to understand variations in marketing effectiveness."),
           p("The dataset can be found ", ext_link(KAGGLE_URL, "here", .noWS = "after"), "."),
           p(class = "render-note", icon("circle-info"), span(class = "render-note-label", "Note:"),
             " Some visualisations may take a few moments to render, particularly when changing filters or selecting different variables."))
  )
)

metrics_tab <- tabPanel(
  "Metrics & Calculations", value = "metrics",
  div(
    class = "metric-guide",
    p("METRIC GUIDE", class = "side-heading metric-guide-heading"),
    div(
      class = "side-card metric-guide-card",
      tags$details(
        class = "side-details metric-guide-details",
        tags$summary("Spend, ROI and CPA"),
        p(strong("Campaign Spend")),
        p("Spend = Acquisition Cost × Conversions."),
        p("In this dataset, Acquisition_Cost represents the cost per conversion. Campaign spend is obtained by multiplying it by the number of conversions."),
        p(strong("Return on Investment (ROI)")),
        p("ROI = (Revenue − Spend) / Spend."),
        p("ROI is displayed as a ratio, not a percentage. For example, ROI = 2 means a net return of ₹2 for every ₹1 spent."),
        p(strong("Cost per Acquisition (CPA)")),
        p("CPA = Spend / Conversions."),
        p("This is the cost incurred for each conversion. Overall CPA is calculated using total spend divided by total conversions."),
        p(strong("Average Order Value (AOV)")),
        p("AOV = Revenue / Conversions."),
        p("This represents the average revenue generated per conversion."),
        p(strong("Relationship between ROI and CPA")),
        p("ROI = AOV / CPA − 1."),
        p("This identity follows from the definitions of Spend, CPA and AOV. ROI and CPA are therefore mathematically related through AOV and should not be interpreted as independent measures.")
      ),
      tags$details(
        class = "side-details metric-guide-details",
        tags$summary("Funnel rates"),
        p(strong("Click-Through Rate (CTR)")),
        p("CTR = (Clicks / Impressions) × 100. The percentage of impressions that resulted in clicks."),
        p(strong("Lead Rate")),
        p("Lead Rate = (Leads / Clicks) × 100. The percentage of clicks that became leads."),
        p(strong("Conversion Rate")),
        p("Conversion Rate = (Conversions / Leads) × 100. The percentage of leads that resulted in conversions."),
        p(strong("Overall Yield")),
        p("Overall Yield = (Conversions / Impressions) × 100. The percentage of impressions that ultimately resulted in conversions."),
        p(strong("Pooled rates")),
        p("Pooled Rate = (Sum of Numerators / Sum of Denominators) × 100."),
        p("Grouped rate comparisons use combined totals, not the arithmetic average of individual campaign rates. Overall CPA uses total spend divided by total conversions; overall ROI uses total revenue and total spend. Where a group comparison is labelled median, it represents the median of campaign-level values.")
      ),
      tags$details(
        class = "side-details metric-guide-details",
        tags$summary("Statistics used"),
        p(strong("Bootstrap confidence intervals")),
        p("Where uncertainty intervals are shown, the dashboard uses 95% bootstrap confidence intervals."),
        p("The resampling unit is the whole campaign. Each bootstrap sample is formed by resampling campaigns, then recalculating the relevant group or portfolio statistic.")
      )
    )
  )
)

# ---- Key Findings Summary: KPI cards + three closed sections (numbers computed from the data) ----
kf_li <- function(label, text) tags$li(strong(paste0(label, ":")), paste0(" ", text))
kf_section <- function(title, ...) {
  tags$details(class = "side-details metric-guide-details", tags$summary(title), tags$ul(class = "guide-list", ...))
}
kf_rg  <- function(x) sprintf("%.1f\u2013%.1f%%", min(x), max(x))
kf_cm  <- P4_MONTH[!P4_MONTH$Partial, ]
kf_q1  <- P4_QUART[P4_QUART$Q == 1, ]
kf_q4  <- P4_QUART[P4_QUART$Q == 4, ]
kf_rev_vs_spend <- if (all(complete_months$Revenue > complete_months$Spend)) {
  "revenue exceeds spend in every complete month"
} else {
  "revenue does not exceed spend in every complete month"
}

findings_tab <- tabPanel(
  "Key Findings Summary", value = "findings",
  div(
    class = "kpi-grid",
    kpi_card("Total spend", fmt_inr(TOT$spend), "Total campaign cost", "coins"),
    kpi_card("Total revenue", fmt_inr(TOT$revenue), "Gross revenue generated", "wallet"),
    kpi_card("Overall ROI", sprintf("%.2f\u00D7", TOT$roi), "Net return per \u20B91 spent", "chart-line"),
    kpi_card("Overall CPA", sprintf("\u20B9%.2f", TOT$cpa), "Cost per conversion", "bullseye"),
    kpi_card("Overall yield", sprintf("%.2f%%", TOT$overall_cr), "Impressions that convert", "filter")
  ),
  p(sprintf("Based on all %s campaigns launched %s.", fmt_int(TOT$campaigns), DATE_RANGE),
    class = "panel-note", style = "margin: 0 0 16px 2px;"),
  div(
    class = "metric-guide",
    div(
      class = "side-card metric-guide-card",
      kf_section(
        "Financial Findings",
        kf_li("Unit Economics", sprintf("Revenue per conversion averages \u20B9%s against a cost per conversion of \u20B9%s, about %.0f\u00D7.",
                                        fmt_int(TOT$revenue / TOT$conv), fmt_int(TOT$cpa), (TOT$revenue / TOT$conv) / TOT$cpa)),
        kf_li("Loss-Making Campaigns", sprintf("%.1f%% of campaigns lose money. They take %.1f%% of spend but earn only %.1f%% of revenue.",
                                               neg_roi_share, P3_ST$loss_spend, P3_ST$loss_rev)),
        kf_li("Uneven Returns", sprintf("Median campaign ROI is %.2f\u00D7 against a mean of %.2f\u00D7. The top 10%% of campaigns earn %.1f%% of revenue.",
                                        median(camp$ROI), mean(camp$ROI), top10_share)),
        kf_li("Stable Over Time", sprintf("Monthly ROI stays between %.2f\u00D7 and %.2f\u00D7, and %s.",
                                          roi_month_min, roi_month_max, kf_rev_vs_spend)),
        kf_li("Group Comparisons", "ROI, CPA and revenue per conversion differ only slightly across audiences, segments, types, languages, channel counts and durations. All confidence intervals overlap."),
        kf_li("Channel Comparisons", "With vs without any channel, the ROI and CPA differences are small and the intervals include zero. Only Google shows higher revenue per conversion (about +\u20B94); with six channels compared, treat this as a lead to verify."),
        kf_li("Combinations", "ROI varies more across pairings of two categories (up to about 16% around the overall) than across single groups (up to about 4%). Pairings are descriptive.")
      ),
      kf_section(
        "Funnel Diagnostics",
        kf_li("Biggest Drop", sprintf("Only %.1f%% of impressions are clicked. %.1f%% of clicks become leads and %.1f%% of leads convert.",
                                      FUNNEL$Prev_Rate[2], FUNNEL$Prev_Rate[3], FUNNEL$Prev_Rate[4])),
        kf_li("Strong vs Weak", sprintf("The top 25%% of campaigns by yield have a CTR of %.1f%% vs %.1f%% (%.1f\u00D7). Their lead rate is %.1f\u00D7 and conversion rate %.1f\u00D7 the weakest. The gap is widest at the click stage.",
                                        kf_q4$CTR, kf_q1$CTR, kf_q4$CTR / kf_q1$CTR, kf_q4$LR / kf_q1$LR, kf_q4$CR / kf_q1$CR)),
        kf_li("Stable Funnel", sprintf("Across complete months, CTR stays within %s, lead rate within %s and conversion rate within %s.",
                                       kf_rg(kf_cm$CTR), kf_rg(kf_cm$LR), kf_rg(kf_cm$CR))),
        kf_li("Group Differences", "Funnel rates differ by under 1 percentage point across all groupings. The only separated interval is conversion rate by language (about 0.6 points, Hindi highest)."),
        kf_li("Pairings", "Funnel rates vary little across category pairings, at most about 7% around the overall rate.")
      ),
      kf_section(
        "Miscellaneous",
        kf_li("Balanced Portfolio", "Campaigns are spread almost evenly across types, audiences and segments (about 20% each), languages (25%) and channel counts (33%)."),
        kf_li("Channel Use", sprintf("Each of the six channels appears in about %.1fK\u2013%.1fK campaigns, so none dominates.",
                                     min(CH_FOOT$Campaigns) / 1e3, max(CH_FOOT$Campaigns) / 1e3)),
        kf_li("Skewed Measures", sprintf("Revenue, conversions, leads, acquisition cost and ROI are strongly right-skewed. A few large campaigns pull the mean above the median (revenue mean %s vs median %s).",
                                         fmt_inr(mean(camp$Revenue)), fmt_inr(median(camp$Revenue)))),
        kf_li("Even Measures", "Duration (5\u201330 days), impressions, CTR, lead rate and conversion rate are spread fairly evenly across their ranges.")
      )
    )
  )
)

data_page <- tabItem("data", fluidRow(tabs("t_data",
                                           overview_tab,
                                           tabPanel("Data Explorer", value = "explorer",
                                                    panel_card("Dataset at a Glance",
                                                               sprintf("The dataset contains %s campaign records and %s variables, covering launch dates from %s. The table below displays the campaign-level records; use search, sorting and pagination to explore the data.",
                                                                       fmt_int(nrow(raw_df)), fmt_int(ncol(raw_df)), DATE_RANGE)),
                                                    panel_card("Campaign Data Table", NULL, DT::DTOutput("dataset_table")),
                                                    panel_card("Data Dictionary", "Descriptions and data types for the variables included in the dataset.",
                                                               tableOutput("dataset_dictionary"))),
                                           findings_tab
)))

uni_page <- tabItem("uni", fluidRow(tabs("t_uni",
                                         tabPanel("Numerical Distributions", value = "num",
                                                  panel_card("Distribution Explorer",
                                                             "Distribution of the selected campaign variable across all campaigns.",
                                                             right = ctrls(checkboxInput("p2_log_x", "Log X-axis", FALSE),
                                                                           checkboxInput("p2_log_y", "Log Y-axis", FALSE),
                                                                           insight_box("p2_dist_ins")),
                                                             plotlyOutput("p2_dist_plot", height = "360px"),
                                                             uiOutput("p2_dist_warn"),
                                                             insight_panel("p2_dist_ins", "p2_dist_note"))),
                                         tabPanel("Categorical Distributions", value = "cat",
                                                  fluidRow(
                                                    column(6, panel_card("Portfolio Mix", "Share of campaigns in each category of the chosen variable",
                                                                         right = ctrls(insight_box("p1_mix_ins")),
                                                                         plotlyOutput("p1_mix_plot", height = "300px"),
                                                                         insight_panel("p1_mix_ins", "p1_mix_note"))),
                                                    column(6, panel_card("Channel Footprint",
                                                                         "Number of campaigns using each channel. Campaigns may use more than one channel.",
                                                                         right = ctrls(insight_box("p1_channel_ins")),
                                                                         plotlyOutput("p1_channel_plot", height = "300px"),
                                                                         insight_panel("p1_channel_ins", "p1_channel_note")))))
)))

bi_page <- tabItem("bi", fluidRow(tabs("t_bi",
                                       tabPanel("Campaign Group Comparisons", value = "grp",
                                                panel_card("Performance Across Campaign Groups", textOutput("p2_cmp_sub", inline = TRUE),
                                                           right = ctrls(insight_box("p2_cmp_ins")),
                                                           plotlyOutput("p2_cmp_plot", height = "320px"),
                                                           insight_panel("p2_cmp_ins", "p2_cmp_note")),
                                                panel_card("Financial Performance by Group",
                                                           "Each dot shows the group's estimated financial metric, calculated using combined campaign totals; bars show 95% bootstrap confidence intervals; dashed line shows the overall value.",
                                                           right = ctrls(insight_box("p3_grp_ins")),
                                                           plotlyOutput("p3_grp_plot", height = "310px"),
                                                           insight_panel("p3_grp_ins", "p3_grp_note"))),
                                       tabPanel("Channel Comparisons", value = "chan",
                                                panel_card("Channel Profitability: With vs Without",
                                                           "Left: Estimated metric for campaigns using and not using each channel. Right: Difference (With \u2212 Without) with 95% bootstrap confidence intervals. Campaigns using multiple channels are counted under each relevant channel.",
                                                           right = ctrls(insight_box("p3_chan_ins")),
                                                           fluidRow(column(6, plotlyOutput("p3_chan_bars", height = "320px")),
                                                                    column(6, plotlyOutput("p3_chan_diff", height = "320px"))),
                                                           insight_panel("p3_chan_ins", "p3_chan_note"))),
                                       tabPanel("Funnel Stage Analysis", value = "stage",
                                                panel_card("Customer Journey Funnel",
                                                           "Number of impressions, clicks, leads and conversions across all campaigns.",
                                                           right = ctrls(insight_box("p1_funnel_ins")),
                                                           plotlyOutput("p1_funnel_plot", height = "360px"),
                                                           insight_panel("p1_funnel_ins", "p1_funnel_note")))
)))

multi_page <- tabItem("multi", fluidRow(tabs("t_multi",
                                             tabPanel("Campaign Economics", value = "econ",
                                                      panel_card("Unit Economics Map",
                                                                 sprintf("Each dot represents a campaign, comparing its cost per conversion (CPA) with revenue per conversion. The scatter plot displays a random sample of %s campaigns.", fmt_int(P3_MAP_N)),
                                                                 right = ctrls(checkboxInput("p3_map_log", "Log scale", TRUE), insight_box("p3_map_ins")),
                                                                 actionButton("p3_resample", sprintf("\u21BB Resample %s campaigns", fmt_int(P3_MAP_N)), class = "btn btn-sm btn-default"),
                                                                 plotlyOutput("p3_map_plot", height = "380px"),
                                                                 insight_panel("p3_map_ins", "p3_map_note"))),
                                             tabPanel("Audience & Campaign Interactions", value = "inter",
                                                      panel_card("Campaign Interaction Heatmap",
                                                                 uiOutput("inter_heat_caption"),
                                                                 right = ctrls(checkboxInput("inter_heat_nums", "Show numbers", FALSE),
                                                                               insight_box("inter_heat_ins")),
                                                                 plotlyOutput("inter_heat_plot", height = "390px"),
                                                                 insight_panel("inter_heat_ins", "inter_heat_note"))),
                                             tabPanel("Funnel Diagnostics", value = "diag",
                                                      panel_card("How High- and Low-Converting Campaigns Differ",
                                                                 "Comparison of pooled funnel rates between the lowest and highest 25% of campaigns, ranked by overall conversion yield (conversions / impressions)",
                                                                 right = ctrls(insight_box("p4_strong_ins")),
                                                                 plotlyOutput("p4_strong_plot", height = "340px"),
                                                                 p("Each rate is calculated using the total counts within each group: clicks / impressions, leads / clicks and conversions / leads.", class = "panel-note"),
                                                                 insight_panel("p4_strong_ins", "p4_strong_note"))),
                                             tabPanel("Performance Trends Over Time", value = "trend",
                                                      conditionalPanel("input.trend_view == 'money'",
                                                                       panel_card("Monthly Revenue, Spend and ROI",
                                                                                  if (partial_month) {
                                                                                    sprintf("Revenue and spend (bars, \u20B9 crore) and ROI (line, right axis) by launch month; * %s is partial because launches stop on %s, so read it as incomplete, not as a decline",
                                                                                            format(last_launch, "%B %Y"), format(last_launch, "%d %b"))
                                                                                  } else "Revenue and spend (bars, \u20B9 crore) and ROI (line, right axis) by launch month",
                                                                                  right = ctrls(insight_box("p1_trend_ins")),
                                                                                  plotlyOutput("p1_trend_plot", height = "370px"),
                                                                                  insight_panel("p1_trend_ins", "p1_trend_note"))),
                                                      conditionalPanel("input.trend_view == 'rates'",
                                                                       panel_card("Funnel Stability by Launch Month",
                                                                                  paste0("Pooled click-through rate (CTR), lead rate and conversion rate by launch month",
                                                                                         if (any(P4_MONTH$Partial)) "; open circle = partial month" else ""),
                                                                                  right = ctrls(insight_box("p4_month_ins")),
                                                                                  plotlyOutput("p4_month_plot", height = "370px"),
                                                                                  insight_panel("p4_month_ins", "p4_month_note"))))
)))

method_page <- tabItem("method", fluidRow(tabs("t_method",
                                               metrics_tab,
                                               tabPanel("Dashboard Guide", value = "guide",
                                                        div(
                                                          class = "metric-guide",
                                                          div(
                                                            class = "side-card metric-guide-card",
                                                            p(strong("Interactivity Guide"), class = "guide-title"),
                                                            tags$ul(
                                                              class = "guide-list",
                                                              tags$li(strong("Navigate:"), " Use the sidebar to switch between Dataset, Univariate, Bivariate and Multivariate Analysis."),
                                                              tags$li(strong("Explore:"), " Use the sidebar dropdowns to select variables, metrics and comparison groups."),
                                                              tags$li(strong("Hover:"), " Hover over chart elements to view exact values and additional details."),
                                                              tags$li(strong("Zoom:"), " Drag across a chart to zoom in; double-click to reset the chart view."),
                                                              tags$li(strong("View Insights:"), " Select Show Insights to reveal key interpretations of a visualisation."),
                                                              tags$li(strong("Download:"), " Hover over a chart to reveal the toolbar and use the camera icon to download it as a PNG."),
                                                              tags$li(strong("Reset:"), " Use Reset All in the sidebar to restore default selections and chart zoom."),
                                                              tags$li(strong("Switch Theme:"), " Use the top-right toggle to switch between light and dark modes.")
                                                            )
                                                          )
                                                        )),
                                               tabPanel("Data Quality & Limitations", value = "quality",
                                                        div(
                                                          class = "metric-guide",
                                                          div(
                                                            class = "side-card metric-guide-card",
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("1. Scope and Generalisability"),
                                                              p("The findings are limited to the campaigns and variables available in this dataset and may not necessarily represent all Nykaa marketing campaigns or other marketing contexts.")
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("2. Incomplete Final Month"),
                                                              p("The final launch month may contain incomplete data because the dataset does not cover the entire calendar month. Comparisons involving this month should therefore be interpreted cautiously.")
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("3. Association, Not Causation"),
                                                              p("The findings describe patterns and associations in the available dataset and should not be interpreted as evidence of causation.")
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("4. Pooled Funnel Rates"),
                                                              p("All funnel rates are pooled rates, calculated using the combined counts within each group rather than the average of individual campaign rates:"),
                                                              tags$ul(
                                                                tags$li("CTR = Total Clicks / Total Impressions × 100"),
                                                                tags$li("Lead Rate = Total Leads / Total Clicks × 100"),
                                                                tags$li("Conversion Rate = Total Conversions / Total Leads × 100")
                                                              )
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("5. Heatmap Interpretation"),
                                                              p("Heatmap colours represent the magnitude of the selected metric across category pairings. Differences in colour are descriptive and do not necessarily indicate statistically meaningful differences. Pairings may contain different numbers of campaigns, and further statistical analysis is required to assess whether observed differences could be explained by sampling variation. These patterns do not establish causal relationships.")
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("6. Bootstrap Confidence Intervals"),
                                                              p("The 95% bootstrap confidence intervals are estimated by resampling whole campaigns and recalculating the relevant statistics. They illustrate uncertainty around the reported estimates."),
                                                              p("Overlapping intervals do not, by themselves, establish whether differences between groups are statistically significant. Similarly, non-overlapping intervals are not a substitute for formal statistical comparisons. Further statistical testing is required to assess the significance of observed differences.")
                                                            ),
                                                            tags$details(
                                                              class = "side-details metric-guide-details",
                                                              tags$summary("7. Overlapping Channel Groups"),
                                                              p("Channel groups are not mutually exclusive. A campaign using multiple channels is included in each relevant channel group. Therefore, comparisons should not be interpreted as the isolated effect of an individual channel.")
                                                            )
                                                          )
                                                        ))
)))

sidebar <- dashboardSidebar(
  width = 260,
  div(class = "sidebar-reset",
      actionButton("reset_all", label = tagList(icon("rotate-left"), " Reset All"),
                   class = "btn btn-default", title = "Reset dashboard controls and plot zoom to their defaults")),
  sidebarMenu(
    id = "sidebar",
    menuItem("Dataset", tabName = "data", icon = icon("database")),
    
    menuItem("Univariate Analysis", tabName = "uni", icon = icon("chart-column")),
    side_when("uni", "t_uni", "num",
              selectInput("p2_var", "Numerical variable", P2_VAR_CHOICES, "Revenue"),
              selectInput("p2_bins", "Number of bins", seq(10, 100, by = 5), 35)),
    side_when("uni", "t_uni", "cat",
              selectInput("p1_mix_var", "Portfolio Mix variable",
                          c("Campaign Type" = "Campaign_Type", "Target Audience" = "Target_Audience",
                            "Customer Segment" = "Customer_Segment", "Language" = "Language",
                            "Channels per campaign" = "Channels_Label"))),
    
    menuItem("Bivariate Analysis", tabName = "bi", icon = icon("chart-line")),
    side_when("bi", "t_bi", "grp",
              tags$h5("Performance across groups", class = "side-group"),
              selectInput("p2_cmp_group", "Compare by", P2_GROUPS, "Customer_Segment"),
              selectInput("p2_cmp_measure", "Measure", P2_MEASURE_CHOICES, "CTR_pct"),
              tags$h5("Financial performance", class = "side-group"),
              selectInput("p3_grp_var", "Compare by", P3_GROUPS, "Campaign_Type"),
              selectInput("p3_grp_metric", "Metric", P3_METRIC_CHOICES, "ROI")),
    side_when("bi", "t_bi", "chan",
              selectInput("p3_chan_metric", "Metric", P3_METRIC_CHOICES, "ROI")),
    
    menuItem("Multivariate Analysis", tabName = "multi", icon = icon("layer-group")),
    side_when("multi", "t_multi", "inter",
              selectInput("heat_x", "X variable", HEAT_VAR_CHOICES, "Target_Audience"),
              selectInput("heat_y", "Y variable", HEAT_VAR_CHOICES, "Campaign_Type"),
              selectInput("heat_metric", "Metric", HEAT_METRIC_CHOICES, "ROI")),
    side_when("multi", "t_multi", "trend",
              selectInput("trend_view", "View", c("Revenue, spend and ROI" = "money", "Funnel stability" = "rates"), selected = "money")),
    
    menuItem("Methodology & Guide", tabName = "method", icon = icon("book"))
  ),
  div(class = "side-built", "*Built with R Shiny")
)

header <- dashboardHeader(
  title = "Nykaa Marketing Intelligence Dashboard", titleWidth = 430,
  tags$li(class = "dropdown theme-li",
          tags$button(id = "theme_toggle_btn", type = "button", class = "theme-toggle-btn",
                      onclick = "window.toggleNykaaTheme()", title = "Switch to dark mode",
                      `aria-label` = "Toggle dark mode",
                      span(class = "icon-moon", icon("moon")), span(class = "icon-sun", icon("sun")))),
  tags$li(class = "dropdown", ext_link(GITHUB_URL, icon("github"), "Source Code"))
)

ui <- dashboardPage(
  header, sidebar,
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"),
      tags$script(HTML("
        try {
          if (localStorage.getItem('nykaa-theme') === 'dark') {
            document.documentElement.classList.add('dark-mode');
          }
        } catch (e) {}
      ")),
      PAGE2_CSS,
      tags$style(HTML(BASE_CSS)),
      tags$style(HTML(SHELL_CSS)),
      tags$script(HTML(THEME_JS)),
      tags$script(HTML("
      Shiny.addCustomMessageHandler('resetPlotlyAxes', function(message) {
        if (!window.Plotly) return;
        document.querySelectorAll('.js-plotly-plot').forEach(function(gd) {
          if (!gd || !gd._fullLayout) return;
          var update = {};
          Object.keys(gd._fullLayout).forEach(function(key) {
            if (/^[xy]axis[0-9]*$/.test(key)) update[key + '.autorange'] = true;
          });
          if (Object.keys(update).length) Plotly.relayout(gd, update);
        });
      });
"))
    ),
    tabItems(data_page, uni_page, bi_page, multi_page, method_page)
  ),
  title = "Nykaa Marketing Intelligence"
)

# ------------------------------------------------------------------------------
# 7. SERVER
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  
  observeEvent(input$reset_all, {
    updateSelectInput(session, "p2_var", selected = "Revenue")
    updateSelectInput(session, "p2_bins", selected = "35")
    updateCheckboxInput(session, "p2_log_x", value = FALSE)
    updateCheckboxInput(session, "p2_log_y", value = FALSE)
    updateSelectInput(session, "p1_mix_var", selected = "Campaign_Type")
    updateSelectInput(session, "p2_cmp_group", selected = "Customer_Segment")
    updateSelectInput(session, "p2_cmp_measure", selected = "CTR_pct")
    updateSelectInput(session, "p3_grp_var", selected = "Campaign_Type")
    updateSelectInput(session, "p3_grp_metric", selected = "ROI")
    updateSelectInput(session, "p3_chan_metric", selected = "ROI")
    updateCheckboxInput(session, "p3_map_log", value = TRUE)
    updateSelectInput(session, "heat_x", selected = "Target_Audience")
    updateSelectInput(session, "heat_y", selected = "Campaign_Type")
    updateSelectInput(session, "heat_metric", selected = "ROI")
    updateCheckboxInput(session, "inter_heat_nums", value = FALSE)
    for (id in c("p2_dist_ins", "p1_mix_ins", "p1_channel_ins", "p2_cmp_ins",
                 "p3_grp_ins", "p3_chan_ins", "p1_funnel_ins", "p3_map_ins",
                 "inter_heat_ins", "p4_strong_ins", "p1_trend_ins", "p4_month_ins")) {
      updateCheckboxInput(session, id, value = FALSE)
    }
    updateSelectInput(session, "trend_view", selected = "money")
    session$onFlushed(function() {
      session$sendCustomMessage("resetPlotlyAxes", list())
    }, once = TRUE)
  }, ignoreInit = TRUE)
  
  page2_server(input, output, session)
  page3_server(input, output, session)
  page4_server(input, output, session)
  
  # ---- Funnel ----
  output$p1_funnel_plot <- renderPlotly({
    plot_ly(
      FUNNEL,
      type = "funnel",
      y = ~Stage, x = ~Value,
      text = ~Label, textinfo = "text", textposition = "auto",
      insidetextfont = list(color = "#FFFFFF", size = 12),
      outsidetextfont = list(color = "#4A4449", size = 12),
      hoverinfo = "text", hovertext = ~Hover,
      marker = list(color = c("#5A4260", "#7B5A80", "#9D5C75", "#C65378")),
      connector = list(fillcolor = "rgba(198,83,120,0.12)")
    ) %>%
      nyk_plot(
        margin = list(l = 90, r = 20, t = 5, b = 5),
        yaxis = list(title = "", autorange = "reversed", categoryorder = "array", categoryarray = FUNNEL$Stage)
      )
  })
  
  # ---- Monthly revenue / spend (bars) + ROI (line, right axis) ----
  output$p1_trend_plot <- renderPlotly({
    m <- MONTHLY
    rev_cols <- ifelse(m$Partial, "rgba(198,83,120,0.35)", "#C65378")
    spd_cols <- ifelse(m$Partial, "rgba(90,66,96,0.35)", "#5A4260")
    
    plot_ly(m, x = ~Label) %>%
      add_bars(y = ~Revenue_Cr, name = "Revenue", marker = list(color = rev_cols),
               hovertemplate = "%{y:,.1f} Cr<extra>Revenue</extra>") %>%
      add_bars(y = ~Spend_Cr, name = "Spend", marker = list(color = spd_cols),
               hovertemplate = "%{y:,.1f} Cr<extra>Spend</extra>") %>%
      add_trace(y = ~ROI, name = "ROI (\u00D7)", type = "scatter", mode = "lines+markers", yaxis = "y2",
                line = list(color = "#E8A33D", width = 2.5), marker = list(color = "#E8A33D", size = 6),
                hovertemplate = "%{y:.2f}\u00D7<extra>ROI</extra>") %>%
      nyk_plot(
        barmode = "group", bargap = 0.25,
        margin = list(l = 55, r = 50, t = 10, b = 60),
        xaxis = list(title = "", categoryorder = "array", categoryarray = m$Label, tickangle = -35, showgrid = FALSE),
        yaxis = list(title = "\u20B9 crore", gridcolor = "#F0E8EC", rangemode = "tozero"),
        yaxis2 = list(title = "ROI (\u00D7)", overlaying = "y", side = "right", showgrid = FALSE,
                      range = c(0, max(m$ROI) * 1.6)),
        legend = list(orientation = "h", x = 0, y = 1.12)
      )
  })
  
  # ---- Portfolio mix (share of campaigns) : donut ----
  p1_mix_data <- reactive({
    req(input$p1_mix_var)
    camp %>%
      count(Category = .data[[input$p1_mix_var]]) %>%
      mutate(Share = n / sum(n) * 100) %>%
      arrange(desc(Share))
  })
  
  output$p1_mix_plot <- renderPlotly({
    d <- p1_mix_data()
    
    plot_ly(
      d, labels = ~Category, values = ~n, type = "pie",
      hole = 0.6, sort = FALSE, direction = "clockwise",
      domain = list(x = c(0, 0.62), y = c(0, 1)),
      marker = list(colors = rep_len(DONUT_COLS, nrow(d)),
                    line = list(color = "rgba(255,255,255,0.8)", width = 1.5)),
      textinfo = "percent", textposition = "inside", insidetextorientation = "horizontal",
      textfont = list(color = "#FFFFFF", size = 11),
      hoverinfo = "text",
      hovertext = ~sprintf("<b>%s</b><br>%s campaigns (%.1f%%)", Category, fmt_int(n), Share)
    ) %>%
      nyk_plot(
        margin = list(l = 5, r = 5, t = 5, b = 5),
        showlegend = TRUE,
        legend = list(orientation = "v", x = 0.68, y = 0.5, xanchor = "left", yanchor = "middle")
      )
  })
  
  # ---- Channel footprint ----
  output$p1_channel_plot <- renderPlotly({
    d <- CH_FOOT %>% arrange(Campaigns)
    plot_ly(
      d,
      x = ~Campaigns, y = ~reorder(Channel, Campaigns),
      type = "bar", orientation = "h",
      marker = list(color = "#7B5A80"),
      text = ~fmt_int(Campaigns), textposition = "outside", cliponaxis = FALSE,
      hoverinfo = "text",
      hovertext = ~sprintf("<b>%s</b><br>%s campaigns (%.1f%% of all)", Channel, fmt_int(Campaigns), Campaigns / TOT$campaigns * 100)
    ) %>%
      nyk_plot(
        margin = list(l = 85, r = 50, t = 5, b = 30),
        xaxis = list(title = "Campaigns", range = c(0, max(d$Campaigns) * 1.2), gridcolor = "#F0E8EC"),
        yaxis = list(title = "")
      )
  })
  
  # ---- Insight texts for page 1 (shown only when "Show insights" is ticked) ----
  output$p1_funnel_note <- renderUI({
    steps <- c("Impressions \u2192 Clicks", "Clicks \u2192 Leads", "Leads \u2192 Conversions")
    rates <- FUNNEL$Prev_Rate[2:4]
    k <- which.min(rates)
    p(class = "panel-note",
      sprintf("The largest drop is %s, where only %.2f%% of the previous stage moves on. Overall yield (conversions \u00F7 impressions) is %.2f%%.",
              steps[k], rates[k], TOT$overall_cr))
  })
  
  output$p1_trend_note <- renderUI({
    cm <- MONTHLY[!MONTHLY$Partial, ]
    below <- sum(cm$Revenue <= cm$Spend)
    lead <- if (below == 0) "Revenue is above spend in every complete month" else sprintf("Revenue is at or below spend in %d of %d complete months", below, nrow(cm))
    p(class = "panel-note",
      sprintf("%s; monthly revenue ranges from \u20B9%.1f Cr to \u20B9%.1f Cr.", lead, min(cm$Revenue_Cr), max(cm$Revenue_Cr)))
  })
  
  output$p1_mix_note <- renderUI({
    d  <- p1_mix_data()
    hi <- d[which.max(d$Share), ]
    lo <- d[which.min(d$Share), ]
    msg <- if (hi$Share - lo$Share < 3) {
      sprintf("Campaigns are spread almost evenly: every group holds between %.1f%% and %.1f%% of campaigns.", lo$Share, hi$Share)
    } else {
      sprintf("'%s' is the largest group (%.1f%% of campaigns) and '%s' the smallest (%.1f%%).",
              as.character(hi$Category), hi$Share, as.character(lo$Category), lo$Share)
    }
    p(class = "panel-note", msg)
  })
  
  output$p1_channel_note <- renderUI({
    d  <- CH_FOOT
    hi <- d[which.max(d$Campaigns), ]
    lo <- d[which.min(d$Campaigns), ]
    hi_pct <- hi$Campaigns / TOT$campaigns * 100
    lo_pct <- lo$Campaigns / TOT$campaigns * 100
    gap <- hi_pct - lo_pct   # percentage points; under 3 counts as "almost even"
    lead <- if (gap < 3) {
      "Campaigns are distributed almost evenly across channels."
    } else {
      sprintf("Channel use is uneven, with %.1f percentage points between the most and least used channels.", gap)
    }
    p(class = "panel-note",
      sprintf("%s %s is the most used (%s campaigns, %.1f%%), while %s is the least used (%s campaigns, %.1f%%).",
              lead, hi$Channel, fmt_int(hi$Campaigns), hi_pct,
              lo$Channel, fmt_int(lo$Campaigns), lo_pct))
  })
  
  # ---- Dataset Explorer: complete campaign table and retained data dictionary ----
  output$dataset_table <- DT::renderDT({
    DT::datatable(
      raw_df,
      rownames = FALSE,
      class = "compact stripe hover nowrap",
      options = list(
        pageLength = 10,
        lengthMenu = c(10, 25, 50, 100),
        scrollX = TRUE,
        autoWidth = FALSE,
        searching = TRUE,
        ordering = TRUE,
        dom = "lfrtip"
      )
    )
  }, server = TRUE)
  
  output$dataset_dictionary <- renderTable({
    DICT
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "xs", digits = 0)
}




shinyApp(ui, server)