# ==============================================================================
# Kenya County Equitable Share Disbursements (FY 2013/14 – FY 2025/26)
# County Raw Lines on Top + All-Region Raw Lines Below (No Region Selector)
# Theme: Kenyan Flag (Black, Red, Green, White) & Coat of Arms (Gold / Ochre)
# ==============================================================================

{
  library(shiny)
  library(bslib)
  library(tidyverse)
  library(scales)
  library(plotly)
  library(ggrepel)
  library(networkD3)
}


# ------------------------------------------------------------------------------
# 1. Heraldic Palette & Helpers
# ------------------------------------------------------------------------------
ke_pal <- list(
  black    = "#111111",
  charcoal = "#1F2421",
  green    = "#006600",
  green_lt = "#E8F3E8",
  red      = "#BB0000",
  red_lt   = "#FDECEC",
  gold     = "#C59B27",
  gold_lt  = "#FBF6E6",
  white    = "#FFFFFF",
  canvas   = "#F6F7F5",
  muted    = "#6B7280",
  border   = "#DCE2DC"
)

province_colors <- c(
  "Nairobi"       = "#111111",
  "Rift Valley"   = "#006600",
  "Eastern"       = "#C59B27",
  "North Eastern" = "#BB0000",
  "Coast"         = "#0284C7",
  "Central"       = "#15803D",
  "Nyanza"        = "#B45309",
  "Western"       = "#6D28D9"
)

spatial_prov_order <- c(
  "Rift Valley", "Eastern", "North Eastern", "Western",
  "Central", "Nyanza", "Nairobi", "Coast"
)

fmt_b <- function(x, digits = 1) {
  paste0("KSh ", comma(round(x, digits)), "B")
}

pop_2019_df <- tribble(
  ~county,            ~pop_2019,
  "Baringo",            666763,
  "Bomet",              875689,
  "Bungoma",           1670570,
  "Busia",              893681,
  "Elgeyo Marakwet",    454480,
  "Embu",               608599,
  "Garissa",            841353,
  "Homa Bay",          1131950,
  "Isiolo",             268002,
  "Kajiado",           1117840,
  "Kakamega",          1867579,
  "Kericho",            901777,
  "Kiambu",            2417735,
  "Kilifi",            1453787,
  "Kirinyaga",          610411,
  "Kisii",             1266860,
  "Kisumu",            1155574,
  "Kitui",             1136187,
  "Kwale",              866820,
  "Laikipia",           518560,
  "Lamu",               143920,
  "Machakos",          1421932,
  "Makueni",            987653,
  "Mandera",            867457,
  "Marsabit",           459785,
  "Meru",              1545714,
  "Migori",            1116436,
  "Mombasa",           1208333,
  "Murang'a",          1056640,
  "Nairobi",           4397073,
  "Nakuru",            2162202,
  "Nandi",              885711,
  "Narok",             1157873,
  "Nyamira",            605576,
  "Nyandarua",          638289,
  "Nyeri",              759164,
  "Samburu",            310327,
  "Siaya",              993183,
  "Taita Taveta",       340671,
  "Tana River",         315943,
  "Tharaka Nithi",      393177,
  "Trans Nzoia",        990341,
  "Turkana",            926976,
  "Uasin Gishu",       1163186,
  "Vihiga",             590013,
  "Wajir",              781263,
  "West Pokot",         621241
)

calc_gini <- function(x) {
  x <- as.numeric(x)
  x <- x[!is.na(x) & x >= 0]
  if (length(x) < 2 || sum(x) == 0) return(NA_real_)
  x <- sort(x)
  n <- length(x)
  (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
}

load_disbursement_data <- function(path = "data/disbursment.csv", unit_scale = 1) {
  if (file.exists(path)) {
    raw_df <- readr::read_csv(path, show_col_types = FALSE)
    county_col <- names(raw_df)[1]
    long_df <- raw_df |>
      rename(county = all_of(county_col)) |>
      pivot_longer(
        cols = -county,
        names_to = "fiscal_year",
        values_to = "value",
        values_transform = list(value = as.character)
      ) |>
      mutate(
        value = parse_number(value, na = c("", "NA", "N/A", "-")),
        fiscal_year = factor(fiscal_year, levels = unique(fiscal_year)),
        start_year = as.integer(sub("/.*", "", as.character(fiscal_year)))
      )
  } else {
    fys <- c(
      "2013/14", "2014/15", "2015/16", "2016/17", "2017/18", "2018/19", "2019/20",
      "2020/21", "2021/22", "2022/23", "2023/24", "2024/25", "2025/26", "2026/27"
    )
    set.seed(2026)
    long_df <- crossing(county = pop_2019_df$county, fiscal_year = factor(fys, levels = fys)) |>
      left_join(pop_2019_df, by = "county") |>
      mutate(
        start_year = as.integer(sub("/.*", "", as.character(fiscal_year))),
        yr_idx = start_year - 2013L,
        shock = case_when(
          start_year == 2019L ~ 0.90,
          start_year == 2021L ~ 0.86,
          TRUE ~ 1.00
        ),
        base_ksh = ((pop_2019 / 1e6) * 2.4e9 + 2.2e9),
        value = round(base_ksh * ((1.072) ^ yr_idx) * shock * runif(n(), 0.96, 1.04), 0)
      ) |>
      select(county, fiscal_year, value, start_year)
    unit_scale <- 1
  }

  med_val <- median(long_df$value[long_df$county != "Grand Total"], na.rm = TRUE)
  if (!is.na(med_val) && med_val < 1e6 && unit_scale == 1) {
    unit_scale <- 1e6
  }

  long_df |>
    filter(!is.na(county), county != "Grand Total", !is.na(value)) |>
    mutate(
      val_ksh = as.numeric(value) * unit_scale,
      val_b   = val_ksh / 1e9,
      province = case_when(
        county %in% c("Mombasa", "Kwale", "Kilifi", "Tana River", "Lamu", "Taita Taveta") ~ "Coast",
        county %in% c("Garissa", "Wajir", "Mandera") ~ "North Eastern",
        county %in% c("Marsabit", "Isiolo", "Meru", "Tharaka Nithi", "Embu", "Kitui", "Machakos", "Makueni") ~ "Eastern",
        county %in% c("Nyandarua", "Nyeri", "Kirinyaga", "Murang'a", "Kiambu") ~ "Central",
        county %in% c(
          "Turkana", "West Pokot", "Samburu", "Trans Nzoia", "Uasin Gishu",
          "Elgeyo Marakwet", "Nandi", "Baringo", "Laikipia", "Nakuru",
          "Narok", "Kajiado", "Kericho", "Bomet"
        ) ~ "Rift Valley",
        county %in% c("Kakamega", "Vihiga", "Bungoma", "Busia") ~ "Western",
        county %in% c("Siaya", "Kisumu", "Homa Bay", "Migori", "Kisii", "Nyamira") ~ "Nyanza",
        county == "Nairobi" ~ "Nairobi",
        TRUE ~ "Other"
      ),
      economic_bloc = case_when(
        county %in% c("Mombasa", "Kwale", "Kilifi", "Tana River", "Lamu", "Taita Taveta") ~ "Coast",
        county %in% c("Garissa", "Wajir", "Mandera") ~ "North Eastern",
        county %in% c("Marsabit", "Isiolo", "Meru", "Tharaka Nithi", "Embu", "Kitui", "Machakos", "Makueni") ~ "Eastern",
        county %in% c("Nyandarua", "Nyeri", "Kirinyaga", "Murang'a", "Kiambu") ~ "Central",
        county %in% c(
          "Turkana", "West Pokot", "Samburu", "Trans Nzoia", "Uasin Gishu",
          "Elgeyo Marakwet", "Nandi", "Baringo", "Laikipia", "Nakuru",
          "Narok", "Kajiado", "Kericho", "Bomet"
        ) ~ "Rift Valley",
        county %in% c("Kakamega", "Vihiga", "Bungoma", "Busia") ~ "Western",
        county %in% c("Siaya", "Kisumu", "Homa Bay", "Migori", "Kisii", "Nyamira") ~ "Nyanza",
        county == "Nairobi" ~ "Nairobi",
        TRUE ~ "Other"
      )
    ) |>
    left_join(pop_2019_df, by = "county") |>
    arrange(county, start_year) |>
    group_by(county) |>
    mutate(
      prev_val_b = lag(val_b),
      yoy_pct    = if_else(!is.na(prev_val_b) & prev_val_b > 0, ((val_b - prev_val_b) / prev_val_b) * 100, NA_real_)
    ) |>
    ungroup() |>
    group_by(start_year, fiscal_year) |>
    mutate(
      nat_year_b = sum(val_b, na.rm = TRUE),
      share_pct  = (val_b / nat_year_b) * 100
    ) |>
    ungroup()
}

base_df <- load_disbursement_data(path = "data/disbursment.csv", unit_scale = 1)

# ------------------------------------------------------------------------------
# 2. UI Definition (Kenyan Flag Theme)
# ------------------------------------------------------------------------------
ke_theme <- bs_theme(
  version = 5,
  bg = ke_pal$canvas,
  fg = ke_pal$black,
  primary = ke_pal$green,
  secondary = ke_pal$gold,
  success = ke_pal$green,
  danger = ke_pal$red,
  base_font = font_google("Plus Jakarta Sans"),
  heading_font = font_google("Space Grotesk")
)

custom_css <- HTML(sprintf("
  .ke-flag-bar {
    height: 6px;
    background: linear-gradient(90deg,
      %s 0%% 32%%,
      %s 32%% 34%%,
      %s 34%% 66%%,
      %s 66%% 68%%,
      %s 68%% 100%%
    );
    border-bottom: 2px solid %s;
  }
  .ke-brand-badge {
    display: inline-block;
    background: %s;
    color: %s;
    border: 1px solid %s;
    padding: 3px 10px;
    border-radius: 999px;
    font-size: 0.72rem;
    font-weight: 700;
    letter-spacing: 0.05em;
    text-transform: uppercase;
  }
  .ke-takeaway {
    background: %s;
    border-left: 4px solid %s;
    padding: 10px 14px;
    border-radius: 6px;
    margin-bottom: 14px;
    font-size: 0.92rem;
  }
  .bslib-value-box {
    border-top: 3px solid %s !important;
  }
", ke_pal$black, ke_pal$white, ke_pal$red, ke_pal$white, ke_pal$green, ke_pal$gold,
   ke_pal$charcoal, ke_pal$gold, ke_pal$gold,
   ke_pal$gold_lt, ke_pal$gold,
   ke_pal$green))

ui <- page_navbar(
  title = tagList(
    span("KENYA FISCAL ATLAS", style = "font-weight:800; letter-spacing:0.04em;"),
    span(" | Equitable Share ", style = "font-weight:400; opacity:0.85; font-size:0.95rem;")
  ),
  theme = ke_theme,
  header = tagList(
    tags$head(tags$style(custom_css)),
    div(class = "ke-flag-bar")
  ),
  sidebar = sidebar(
    width = 290,
    bg = ke_pal$white,
    div(class = "ke-brand-badge", "Disbursement to Counties · Financial Year 2013/2014 – 2025/2026"),
    br(), br(),
    sliderInput(
      "yr_range",
      "Fiscal Year Window",
      min = min(base_df$start_year, na.rm = TRUE),
      max = max(base_df$start_year, na.rm = TRUE),
      value = c(min(base_df$start_year, na.rm = TRUE), max(base_df$start_year, na.rm = TRUE)),
      sep = "",
      step = 1
    ),
    selectInput(
      "prov_filter",
      "Region Filter (Tabs 1, 3 & 4)",
      choices = c("All Regions", spatial_prov_order),
      selected = "All Regions"
    ),
    selectizeInput(
      "county_compare",
      "Counties to Compare (Raw Lines)",
      choices = sort(unique(base_df$county)),
      selected = c("Nairobi", "Nakuru", "Kakamega", "Turkana", "Kilifi", "Lamu"),
      multiple = TRUE
    ),
    radioButtons(
      "audience_mode",
      "Narrative Mode",
      choices = c(
        "Summary" = "plain",
        "Technical Notes" = "tech"
      ),
      selected = "plain"
    ),
    hr(),
    helpText("All aggregate allocations are harmonized in KSh Billions (B). Per-capita figures use 2019 KNBS Census counts.")
  ),

  # ---------------- TAB 1: Macro & Waterfall ----------------
  nav_panel(
    title = "1. National Bridge & Shocks",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Cumulative Allocation",
        value = textOutput("kpi_cum_b"),
        showcase = icon("landmark"),
        theme = "success"
      ),
      value_box(
        title = "Terminal Year Pool",
        value = textOutput("kpi_latest_b"),
        showcase = icon("coins"),
        theme = "warning"
      ),
      value_box(
        title = "Compound Annual Growth",
        value = textOutput("kpi_cagr"),
        showcase = icon("chart-line"),
        theme = "dark"
      ),
      value_box(
        title = "Allocation Gini Index",
        value = textOutput("kpi_gini"),
        showcase = icon("scale-balanced"),
        theme = "danger"
      )
    ),
    uiOutput("callout_macro"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header("National Equitable Share Bridge (KSh Billions)"),
        plotlyOutput("plot_waterfall", height = "460px")
      ),
      card(
        full_screen = TRUE,
        card_header("Year-over-Year Fiscal Shock Heatmap (% Change)"),
        plotlyOutput("plot_shock_heatmap", height = "460px")
      )
    )
  ),

  # ---------------- TAB 2: County Raw Lines (Left) & All-Region Raw Lines (Right) ----------------
  nav_panel(
    title = "2. County & Regional Comparisons",
    uiOutput("callout_geofacet"),
    layout_columns(
      col_widths = c(6, 6),
      card(
      full_screen = TRUE,
      card_header("County-Level Raw Allocation Comparison (KSh Billions)"),
      plotlyOutput("plot_county_raw_lines", height = "440px")
    ),
    card(
      full_screen = TRUE,
      card_header("Regional-Level Raw Allocation Comparison (KSh Billions)"),
      plotlyOutput("plot_regional_raw_lines", height = "460px")
    )
    )
  ),

  # ---------------- TAB 3: Equity & Regional Allocation ----------------
  nav_panel(
    title = "3. Equity & Regional Allocation",
    uiOutput("callout_equity"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header("Equity Quadrant: Per Capita (2019 Census) vs. CAGR"),
        plotlyOutput("plot_equity_quadrant", height = "540px")
      ),
      card(
        full_screen = TRUE,
        card_header("Marimekko Map: Population Share vs. Per Capita Allocation"),
        plotlyOutput("plot_mekko", height = "540px")
      )
    )
  ),

  # ---------------- TAB 4: Flows & Expansion Gaps ----------------
  nav_panel(
    title = "4. Flows & Expansion Gaps",
    uiOutput("callout_flows"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header("Sankey Network: Cumulative Revenue Partitioning (KSh Billions)"),
        sankeyNetworkOutput("plot_sankey", height = "660px")
      ),
      card(
        full_screen = TRUE,
        card_header("Period-over-Period Dumbbell Expansion Gap (KSh Billions)"),
        plotlyOutput("plot_dumbbell", height = "660px")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 3. Server Logic
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  filtered_df <- reactive({
    df <- base_df |>
      filter(
        start_year >= input$yr_range[1],
        start_year <= input$yr_range[2]
      )
    if (!is.null(input$prov_filter) && input$prov_filter != "All Regions") {
      df <- df |> filter(province == input$prov_filter)
    }
    df
  })

  national_series_df <- reactive({
    base_df |>
      filter(start_year >= input$yr_range[1], start_year <= input$yr_range[2]) |>
      group_by(fiscal_year, start_year) |>
      summarise(national_total_b = sum(val_b, na.rm = TRUE), .groups = "drop") |>
      arrange(start_year) |>
      mutate(
        prev_b = lag(national_total_b),
        yoy_delta_b = national_total_b - prev_b,
        yoy_pct = if_else(!is.na(prev_b) & prev_b > 0, (yoy_delta_b / prev_b) * 100, NA_real_)
      )
  })

  county_summary_df <- reactive({
    df <- filtered_df()
    req(nrow(df) > 0)

    df |>
      arrange(county, start_year) |>
      group_by(county, province, economic_bloc, pop_2019) |>
      summarise(
        n_years = n_distinct(start_year),
        cum_b = sum(val_b, na.rm = TRUE),
        avg_annual_ksh = mean(val_ksh, na.rm = TRUE),
        val_start = first(val_b),
        val_end = last(val_b),
        cagr_pct = if_else(n_years > 1 & val_start > 0, ((val_end / val_start)^(1 / (n_years - 1)) - 1) * 100, 0),
        .groups = "drop"
      ) |>
      mutate(
        per_capita_2019 = avg_annual_ksh / as.numeric(pop_2019),
        share_pct = (cum_b / sum(cum_b, na.rm = TRUE)) * 100
      ) |>
      arrange(desc(cum_b))
  })

  # ---- KPI Cards ----
  output$kpi_cum_b <- renderText({
    fmt_b(sum(national_series_df()$national_total_b, na.rm = TRUE), digits = 1)
  })

  output$kpi_latest_b <- renderText({
    s <- national_series_df()
    fmt_b(last(s$national_total_b), digits = 1)
  })

  output$kpi_cagr <- renderText({
    s <- national_series_df()
    n_p <- max(nrow(s) - 1, 1)
    cagr <- ((last(s$national_total_b) / first(s$national_total_b))^(1 / n_p) - 1) * 100
    sprintf("%+.2f%%", cagr)
  })

  output$kpi_gini <- renderText({
    g <- calc_gini(county_summary_df()$cum_b)
    if (is.na(g)) "N/A" else sprintf("%.3f", g)
  })

  # ---- Callouts ----
  output$callout_macro <- renderUI({
    if (input$audience_mode == "plain") {
      div(class = "ke-takeaway",
          strong("Key Takeaway: "),
          "Green bars show how much new money was added to the national county pot each year, while red bars and red heatmap cells spotlight fiscal squeeze years.")
    } else {
      div(class = "ke-takeaway",
          strong("Technical Note: "),
          "The waterfall bridges baseline to terminal pool via annual first differences (ΔY_t in KSh Billions); the Gini index measures cross-sectional concentration across selected counties.")
    }
  })

  output$callout_geofacet <- renderUI({
    if (input$audience_mode == "plain") {
      div(class = "ke-takeaway",
          strong("Key Takeaway: "),
          "The chart on the left compares raw shilling budgets (in KSh Billions) for your chosen counties, while the chart on the right shows all 8 regions together in raw KSh Billions so you can see how regional totals stack up.")
    } else {
      div(class = "ke-takeaway",
          strong("Technical Note: "),
          "Both charts plot nominal disbursements in KSh Billions across the selected fiscal-year window; the regional panel aggregates all constituent counties across all 8 former provinces without region-filter exclusion.")
    }
  })

  output$callout_equity <- renderUI({
    if (input$audience_mode == "plain") {
      div(class = "ke-takeaway",
          strong("Key Takeaway: "),
          "Populous regions like Nairobi and Central receive large total budgets but fewer shillings per resident, whereas frontier regions like North Eastern receive higher per-person allocations to close infrastructure gaps.")
    } else {
      div(class = "ke-takeaway",
          strong("Technical Note: "),
          "Per-capita metrics divide mean annual KSh disbursements by 2019 KNBS Census counts; Marimekko rectangle areas equal total regional funding (Pop Share × Per Capita).")
    }
  })

  output$callout_flows <- renderUI({
    if (input$audience_mode == "plain") {
      div(class = "ke-takeaway",
          strong("Key Takeaway: "),
          "The flow diagram traces how total shillings divide across economic blocs and funding tiers, while the dumbbell chart ranks counties by how many billions their annual budget grew from start to end.")
    } else {
      div(class = "ke-takeaway",
          strong("Technical Note: "),
          "Both charts express cumulative and annual disbursements on a harmonized KSh Billions scale, ranking counties by absolute net expansion (End − Start).")
    }
  })

  # ---- 1. Waterfall Bridge ----
  output$plot_waterfall <- renderPlotly({
    nat_df <- national_series_df()
    req(nrow(nat_df) >= 2)

    first_row <- nat_df[1, ]
    last_row  <- nat_df[nrow(nat_df), ]
    mid_rows  <- nat_df[-1, ]

    wf_df <- bind_rows(
      tibble(
        label = as.character(first_row$fiscal_year),
        y_val = first_row$national_total_b,
        measure = "absolute",
        bar_text = sprintf("%.1fB", first_row$national_total_b),
        hover_text = paste0("<b>", first_row$fiscal_year, " (Baseline)</b><br>National Pool: ", fmt_b(first_row$national_total_b, 2))
      ),
      tibble(
        label = as.character(mid_rows$fiscal_year),
        y_val = mid_rows$yoy_delta_b,
        measure = "relative",
        bar_text = sprintf("%+.1fB", mid_rows$yoy_delta_b),
        hover_text = paste0(
          "<b>", mid_rows$fiscal_year, "</b><br>",
          "YoY Change: ", sprintf("%+.2f", mid_rows$yoy_delta_b), "B (", sprintf("%+.1f%%", mid_rows$yoy_pct), ")<br>",
          "Prior Year: ", fmt_b(mid_rows$prev_b, 2), "<br>",
          "Current Year: ", fmt_b(mid_rows$national_total_b, 2)
        )
      ),
      tibble(
        label = paste0(last_row$fiscal_year, "\n(End)"),
        y_val = last_row$national_total_b,
        measure = "total",
        bar_text = sprintf("%.1fB", last_row$national_total_b),
        hover_text = paste0("<b>", last_row$fiscal_year, " (Terminal Pool)</b><br>Annual Pool: ", fmt_b(last_row$national_total_b, 2))
      )
    ) |>
      mutate(label = factor(label, levels = label))

    plot_ly(
      data = wf_df,
      x = ~label, y = ~y_val, measure = ~measure,
      text = ~bar_text, hovertext = ~hover_text, hoverinfo = "text",
      type = "waterfall", textposition = "outside",
      increasing = list(marker = list(color = ke_pal$green)),
      decreasing = list(marker = list(color = ke_pal$red)),
      totals = list(marker = list(color = ke_pal$gold)),
      connector = list(line = list(color = ke_pal$muted, width = 1, dash = "dot"))
    ) |>
      layout(
        paper_bgcolor = ke_pal$white, plot_bgcolor = ke_pal$white,
        xaxis = list(title = "Fiscal Year", tickangle = -35),
        yaxis = list(title = "Equitable Share (KSh Billions)", ticksuffix = "B", gridcolor = "#EEF1EE"),
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        margin = list(t = 35, b = 75, l = 65, r = 20)
      )
  })

  # ---- 2. YoY Shock Heatmap ----
  output$plot_shock_heatmap <- renderPlotly({
    shock_df <- filtered_df() |>
      group_by(county) |>
      mutate(cum_total_b = sum(val_b, na.rm = TRUE)) |>
      ungroup() |>
      filter(!is.na(yoy_pct)) |>
      mutate(
        county = fct_reorder(county, cum_total_b, .fun = max),
        fiscal_year = factor(fiscal_year, levels = unique(fiscal_year[order(start_year)])),
        tooltip_text = paste0(
          "<b>County:</b> ", county, " (", province, ")",
          "<br><b>Fiscal Year:</b> ", fiscal_year,
          "<br><b>Allocation:</b> ", fmt_b(val_b, 2),
          "<br><b>Prior Year:</b> ", fmt_b(prev_val_b, 2),
          "<br><b>YoY Change:</b> ", sprintf("%+.1f%%", yoy_pct)
        )
      )

    p <- ggplot(shock_df, aes(x = fiscal_year, y = county, fill = yoy_pct, text = tooltip_text)) +
      geom_tile(color = ke_pal$white, linewidth = 0.35) +
      scale_fill_gradient2(
        low = ke_pal$red, mid = ke_pal$white, high = ke_pal$green, midpoint = 0,
        limits = c(-30, 30), oob = squish,
        labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%"), name = "YoY %"
      ) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 10) +
      theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1), axis.text.y = element_text(size = 7.5))

    ggplotly(p, tooltip = "text") |>
      layout(
        paper_bgcolor = ke_pal$white,
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        margin = list(l = 110, r = 20, t = 20, b = 60)
      )
  })

  # ---- 3. County-Level Raw Allocation Comparison (Top on Tab 2) ----
  output$plot_county_raw_lines <- renderPlotly({
    sel_counties <- input$county_compare
    if (is.null(sel_counties) || length(sel_counties) == 0) {
      sel_counties <- c("Nairobi", "Nakuru", "Kakamega", "Turkana")
    }

    c_df <- base_df |>
      filter(
        start_year >= input$yr_range[1],
        start_year <= input$yr_range[2],
        county %in% sel_counties
      ) |>
      arrange(county, start_year) |>
      mutate(
        hover_txt = paste0(
          "<b>", county, "</b> (", province, ")<br>",
          "Fiscal Year: ", fiscal_year, "<br>",
          "Raw Allocation: ", fmt_b(val_b, 2), "<br>",
          "YoY Change: ", if_else(is.na(yoy_pct), "Baseline", sprintf("%+.1f%%", yoy_pct))
        )
      )

    plot_ly(
      data = c_df,
      x = ~fiscal_year,
      y = ~val_b,
      color = ~county,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.6),
      marker = list(size = 7),
      text = ~hover_txt,
      hoverinfo = "text"
    ) |>
      layout(
        paper_bgcolor = ke_pal$white,
        plot_bgcolor = ke_pal$white,
        xaxis = list(title = "Fiscal Year", tickangle = -30, gridcolor = "#EEF1EE"),
        yaxis = list(title = "Raw Allocation (KSh Billions)", ticksuffix = "B", gridcolor = "#EEF1EE"),
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        legend = list(orientation = "h", y = -0.22),
        margin = list(t = 25, b = 85, l = 65, r = 20)
      )
  })

  # ---- 4. Regional-Level Raw Allocation Comparison — All 8 Regions (Below on Tab 2) ----
  output$plot_regional_raw_lines <- renderPlotly({
    reg_raw_df <- base_df |>
      filter(
        start_year >= input$yr_range[1],
        start_year <= input$yr_range[2]
      ) |>
      group_by(province, fiscal_year, start_year) |>
      summarise(
        reg_b = sum(val_b, na.rm = TRUE),
        prev_reg_b = sum(prev_val_b, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(province, start_year) |>
      group_by(province) |>
      mutate(
        lag_b = lag(reg_b),
        reg_yoy_pct = if_else(!is.na(lag_b) & lag_b > 0, ((reg_b - lag_b) / lag_b) * 100, NA_real_),
        province = factor(province, levels = spatial_prov_order),
        hover_txt = paste0(
          "<b>Region:</b> ", province, "<br>",
          "<b>Fiscal Year:</b> ", fiscal_year, "<br>",
          "<b>Regional Raw Allocation:</b> ", fmt_b(reg_b, 2), "<br>",
          "<b>YoY Change:</b> ", if_else(is.na(reg_yoy_pct), "Baseline", sprintf("%+.1f%%", reg_yoy_pct))
        )
      ) |>
      ungroup()

    plot_ly(
      data = reg_raw_df,
      x = ~fiscal_year,
      y = ~reg_b,
      color = ~province,
      colors = province_colors,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.8),
      marker = list(size = 7),
      text = ~hover_txt,
      hoverinfo = "text"
    ) |>
      layout(
        paper_bgcolor = ke_pal$white,
        plot_bgcolor = ke_pal$white,
        xaxis = list(title = "Fiscal Year", tickangle = -30, gridcolor = "#EEF1EE"),
        yaxis = list(title = "Regional Raw Allocation (KSh Billions)", ticksuffix = "B", gridcolor = "#EEF1EE"),
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        legend = list(orientation = "h", y = -0.22),
        margin = list(t = 25, b = 85, l = 65, r = 20)
      )
  })

  # ---- 5. Equity Quadrant ----
  output$plot_equity_quadrant <- renderPlotly({
    eq_df <- county_summary_df()
    req(nrow(eq_df) > 0)

    med_pc <- median(eq_df$per_capita_2019, na.rm = TRUE)
    med_cg <- median(eq_df$cagr_pct, na.rm = TRUE)
    min_b  <- min(eq_df$cum_b, na.rm = TRUE)
    max_b  <- max(eq_df$cum_b, na.rm = TRUE)

    eq_df <- eq_df |>
      mutate(
        marker_px = if (max_b > min_b) 12 + 32 * sqrt((cum_b - min_b) / (max_b - min_b)) else 22,
        hover_txt = paste0(
          "<b>", county, "</b> (", province, ")<br>",
          "Per Capita (2019 Pop.): KSh ", comma(round(per_capita_2019, 0)), "/yr<br>",
          "Period CAGR: ", sprintf("%+.2f%%", cagr_pct), "<br>",
          "Cumulative Allocation: ", fmt_b(cum_b, 2), "<br>",
          "2019 Census Pop.: ", comma(pop_2019)
        )
      )

    plot_ly(
      data = eq_df,
      x = ~per_capita_2019, y = ~cagr_pct, color = ~province, colors = province_colors,
      text = ~county, hovertext = ~hover_txt, hoverinfo = "text",
      type = "scatter", mode = "markers",
      marker = list(size = ~marker_px, sizemode = "diameter", opacity = 0.85, line = list(color = ke_pal$white, width = 1.5))
    ) |>
      layout(
        paper_bgcolor = ke_pal$white, plot_bgcolor = ke_pal$white,
        xaxis = list(title = "Annual Avg Per Capita (2019 Census, KSh)", tickprefix = "KSh ", gridcolor = "#EEF1EE"),
        yaxis = list(title = "Period CAGR (%)", ticksuffix = "%", gridcolor = "#EEF1EE"),
        shapes = list(
          list(type = "line", x0 = med_pc, x1 = med_pc, y0 = 0, y1 = 1, yref = "paper", line = list(color = ke_pal$gold, width = 1.6, dash = "dash")),
          list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = med_cg, y1 = med_cg, line = list(color = ke_pal$gold, width = 1.6, dash = "dash"))
        ),
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        legend = list(orientation = "h", y = -0.18),
        margin = list(t = 30, b = 80, l = 65, r = 20)
      )
  })

  # ---- 6. Marimekko Map ----
  output$plot_mekko <- renderPlotly({
    m_df <- filtered_df() |>
      group_by(county, province) |>
      summarise(
        avg_annual_ksh = mean(val_ksh, na.rm = TRUE),
        cum_b = sum(val_b, na.rm = TRUE),
        pop_2019 = first(pop_2019),
        .groups = "drop"
      ) |>
      group_by(province) |>
      summarise(
        reg_pop = sum(as.numeric(pop_2019), na.rm = TRUE),
        reg_avg_b = sum(avg_annual_ksh, na.rm = TRUE) / 1e9,
        reg_cum_b = sum(cum_b, na.rm = TRUE),
        per_capita_ksh = sum(avg_annual_ksh, na.rm = TRUE) / reg_pop,
        .groups = "drop"
      ) |>
      arrange(desc(per_capita_ksh)) |>
      mutate(
        pop_share_pct = (reg_pop / sum(reg_pop)) * 100,
        fund_share_pct = (reg_avg_b / sum(reg_avg_b)) * 100,
        xmax = cumsum(pop_share_pct),
        xmin = lag(xmax, default = 0),
        xmid = (xmin + xmax) / 2,
        hover_text = paste0(
          "<b>", province, "</b><br>",
          "2019 Pop. Share (Width): ", sprintf("%.1f%%", pop_share_pct), "<br>",
          "Avg Per Capita (Height): KSh ", comma(round(per_capita_ksh, 0)), "/yr<br>",
          "Avg Annual Funding: ", fmt_b(reg_avg_b, 2), " (", sprintf("%.1f%%", fund_share_pct), " pool)<br>",
          "Cumulative Funding: ", fmt_b(reg_cum_b, 1)
        )
      )

    nat_pc <- (sum(m_df$reg_avg_b) * 1e9) / sum(m_df$reg_pop)

    p_m <- ggplot(m_df) +
      geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = per_capita_ksh, fill = province, text = hover_text), color = ke_pal$white, linewidth = 0.9) +
      geom_hline(yintercept = nat_pc, linetype = "dashed", color = ke_pal$gold, linewidth = 0.8) +
      scale_fill_manual(values = province_colors, guide = "none") +
      scale_x_continuous(breaks = m_df$xmid, labels = paste0(m_df$province, "\n(", sprintf("%.1f%%", m_df$pop_share_pct), ")"), expand = c(0.01, 0.01)) +
      scale_y_continuous(labels = function(x) paste0("KSh ", comma(x))) +
      labs(x = "Region Population Share %", y = "Avg Annual Per Capita (KSh)") +
      theme_minimal(base_size = 10) +
      theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 25, hjust = 1, size = 8.5, face = "bold"))

    ggplotly(p_m, tooltip = "text") |>
      layout(
        paper_bgcolor = ke_pal$white,
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        margin = list(t = 25, b = 90)
      )
  })

  # ---- 7. Sankey Network ----
  output$plot_sankey <- renderSankeyNetwork({
    f_df <- county_summary_df() |>
      mutate(
        cum_rank = min_rank(desc(cum_b)),
        funding_tier = case_when(
          cum_rank <= 10 ~ "Top 10 Recipients",
          cum_rank <= 37 ~ "Middle 27 Counties",
          TRUE ~ "Bottom 10 Recipients"
        ),
        national_pool = "National Equitable Share"
      )

    l1 <- f_df |> group_by(source_name = national_pool, target_name = economic_bloc) |> summarise(value = round(sum(cum_b, na.rm = TRUE), 2), .groups = "drop")
    l2 <- f_df |> group_by(source_name = economic_bloc, target_name = funding_tier) |> summarise(value = round(sum(cum_b, na.rm = TRUE), 2), .groups = "drop")
    links_all <- bind_rows(l1, l2)

    nodes_df <- tibble(name = unique(c(links_all$source_name, links_all$target_name))) |>
      mutate(node_id = row_number() - 1L)

    links_d3 <- links_all |>
      left_join(nodes_df, by = c("source_name" = "name")) |> rename(source = node_id) |>
      left_join(nodes_df, by = c("target_name" = "name")) |> rename(target = node_id) |>
      select(source, target, value) |> as.data.frame()

    sankeyNetwork(
      Links = links_d3, Nodes = select(nodes_df, name) |> as.data.frame(),
      Source = "source", Target = "target", Value = "value", NodeID = "name",
      units = "KSh B", fontSize = 13, nodeWidth = 26, nodePadding = 14, sinksRight = TRUE
    )
  })

  # ---- 8. Dumbbell Expansion Gap ----
  output$plot_dumbbell <- renderPlotly({
    df <- filtered_df()
    yrs <- sort(unique(df$start_year))
    req(length(yrs) >= 2)

    d_df <- df |>
      filter(start_year %in% c(min(yrs), max(yrs))) |>
      mutate(period_tag = if_else(start_year == min(yrs), "Start", "End")) |>
      select(county, province, period_tag, val_b) |>
      pivot_wider(names_from = period_tag, values_from = val_b) |>
      mutate(
        abs_chg = End - Start,
        pct_chg = if_else(Start > 0, ((End - Start) / Start) * 100, NA_real_),
        county_ord = fct_reorder(county, abs_chg, .fun = max, .na_rm = TRUE)
      )

    ord_lvls <- levels(d_df$county_ord)
    d_df <- d_df |> mutate(county_f = factor(county, levels = ord_lvls))

    plot_ly() |>
      add_segments(data = d_df, x = ~Start, xend = ~End, y = ~county_f, yend = ~county_f, line = list(color = ke_pal$gold, width = 2.2), showlegend = FALSE, hoverinfo = "none") |>
      add_markers(
        data = d_df, x = ~Start, y = ~county_f, name = paste0("FY ", min(yrs)), marker = list(color = ke_pal$black, size = 7),
        text = ~paste0("<b>", county, "</b> (", province, ")<br>Start (FY ", min(yrs), "): ", fmt_b(Start, 2), "<br>End (FY ", max(yrs), "): ", fmt_b(End, 2), "<br>Net Expansion: ", sprintf("%+.2f", abs_chg), "B (", sprintf("%+.1f%%", pct_chg), ")"),
        hoverinfo = "text"
      ) |>
      add_markers(
        data = d_df, x = ~End, y = ~county_f, name = paste0("FY ", max(yrs)), marker = list(color = ke_pal$green, size = 8),
        text = ~paste0("<b>", county, "</b> (", province, ")<br>End (FY ", max(yrs), "): ", fmt_b(End, 2), "<br>Start (FY ", min(yrs), "): ", fmt_b(Start, 2), "<br>Net Expansion: ", sprintf("%+.2f", abs_chg), "B (", sprintf("%+.1f%%", pct_chg), ")"),
        hoverinfo = "text"
      ) |>
      layout(
        paper_bgcolor = ke_pal$white, plot_bgcolor = ke_pal$white,
        xaxis = list(title = "Annual Allocation (KSh Billions)", ticksuffix = "B", gridcolor = "#EEF1EE"),
        yaxis = list(title = "", categoryorder = "array", categoryarray = ord_lvls),
        hoverlabel = list(bgcolor = ke_pal$white, font = list(color = ke_pal$black, size = 12)),
        legend = list(orientation = "h", y = -0.08),
        margin = list(l = 120, r = 25, t = 20, b = 60)
      )
  })
}

shinyApp(ui = ui, server = server)

rsconnect::setAccountInfo(name='gody-wambete',
			  token='D535B927BE725D91EDAF11B91EC56F01',
			  secret='+Bw1mWpZx6JxaqjMjD+C9QVM5cwLh0/u5+GfLb+c')

rsconnect::deployApp()
